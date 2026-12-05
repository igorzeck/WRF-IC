# ==============================================================================
# Análise de ROI Computacional, Downscaling de Superfície e Comparação GFS vs. WRF+MOS
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(yaml)
  library(glmnet)
  library(lightgbm)
})

set.seed(42)

# 1. Caminhos e Validação de Entradas ----
caminho_treino     <- "datasets/processados/train_cv_wrf_metar_historical.csv"
caminho_teste      <- "datasets/processados/test_sbgl_june2026.csv"
caminho_gfs        <- "datasets/gfs_2026-06-01_2026-06-30.csv"
caminho_metar      <- "datasets/metar/metar_SBGL_2026_lmlt.csv"
caminho_wrfout_csv <- "datasets/wrfout_d04_2026-06-01_2026-06-30.csv"
caminho_etapas     <- "etl/configs/etapas.yaml"
caminho_bench_reg  <- "recursos/benchmark/tabela_benchmark_algoritmos.csv"

dir_bench <- "recursos/benchmark"

entradas_obrigatorias <- c(
  caminho_treino, caminho_teste, caminho_gfs,
  caminho_metar, caminho_wrfout_csv, caminho_etapas, caminho_bench_reg
)
for (arq in entradas_obrigatorias) {
  if (!file.exists(arq)) {
    stop("ERRO: Arquivo obrigatório não encontrado: ", arq)
  }
}

message("=== Iniciando Análise de ROI Computacional e Baseline GFS vs. WRF+MOS (Fase 2) ===")

# 2. Funções Auxiliares (Anti-Leakage e Métricas) ----

# Prepara matrizes numéricas de treino e teste com imputação pela mediana e Z-score do treino.
preparar_matriz_features <- function(df_treino, df_teste) {
  colunas_meta <- c("datetime_hora", "datetime", "time_local",
                    "is_fog_severe", "is_fog_operational", "metar_vis_m")
  candidatas <- setdiff(names(df_treino), colunas_meta)
  validas <- candidatas[sapply(df_treino[candidatas], function(col) {
    is.numeric(col) && sum(!is.na(col)) > 0 && var(col, na.rm = TRUE) > 1e-7
  })]

  X_tr_df <- df_treino[, validas]
  X_te_df <- df_teste[, validas]

  medianas <- sapply(X_tr_df, median, na.rm = TRUE)
  for (col in validas) {
    X_tr_df[[col]][is.na(X_tr_df[[col]])] <- medianas[col]
    X_te_df[[col]][is.na(X_te_df[[col]])] <- medianas[col]
  }

  X_tr_mat <- as.matrix(X_tr_df)
  X_te_mat <- as.matrix(X_te_df)

  medias  <- colMeans(X_tr_mat)
  desvios <- apply(X_tr_mat, 2, sd)
  desvios[desvios == 0] <- 1.0

  list(
    features = validas,
    X_tr_mat = X_tr_mat,
    X_te_mat = X_te_mat,
    X_tr_std = scale(X_tr_mat, center = medias, scale = desvios),
    X_te_std = scale(X_te_mat, center = medias, scale = desvios)
  )
}

# Calcula métricas contínuas de regressão para visibilidade ou variáveis meteorológicas.
calcular_metricas_continuas <- function(y_real, y_pred) {
  validos <- !is.na(y_real) & !is.na(y_pred)
  yr <- y_real[validos]
  yp <- y_pred[validos]

  res    <- yp - yr
  rmse   <- sqrt(mean(res^2))
  mae    <- mean(abs(res))
  bias   <- mean(res)
  r_val  <- suppressWarnings(tryCatch(cor(yr, yp), error = function(e) NA_real_))
  ss_res <- sum(res^2)
  ss_tot <- sum((yr - mean(yr))^2)
  r2     <- if (ss_tot > 0) 1.0 - (ss_res / ss_tot) else NA_real_

  list(
    N = length(yr),
    RMSE = round(rmse, 4),
    MAE = round(mae, 4),
    Bias = round(bias, 4),
    R2 = round(r2, 4),
    Pearson_r = round(r_val, 4)
  )
}

# Calcula métricas de classificação binária (POD, FAR, F1, CSI, HSS).
calcular_metricas_binarias <- function(y_real, y_pred_bin) {
  TP <- sum(y_pred_bin == 1L & y_real == 1L, na.rm = TRUE)
  FP <- sum(y_pred_bin == 1L & y_real == 0L, na.rm = TRUE)
  FN <- sum(y_pred_bin == 0L & y_real == 1L, na.rm = TRUE)
  TN <- sum(y_pred_bin == 0L & y_real == 0L, na.rm = TRUE)

  prec <- if ((TP + FP) > 0) TP / (TP + FP) else 0.0
  pod  <- if ((TP + FN) > 0) TP / (TP + FN) else 0.0
  far  <- if ((TP + FP) > 0) FP / (TP + FP) else 0.0
  f1   <- if ((prec + pod) > 0) 2.0 * prec * pod / (prec + pod) else 0.0
  csi  <- if ((TP + FP + FN) > 0) TP / (TP + FP + FN) else 0.0

  denom_hss <- as.numeric(TP + FN) * as.numeric(FN + TN) +
               as.numeric(TP + FP) * as.numeric(FP + TN)
  hss <- if (denom_hss > 0) {
    2.0 * (as.numeric(TP) * as.numeric(TN) - as.numeric(FP) * as.numeric(FN)) / denom_hss
  } else {
    0.0
  }

  list(
    TP = TP, FP = FP, FN = FN, TN = TN,
    POD = round(pod, 4),
    FAR = round(far, 4),
    F1_Score = round(f1, 4),
    CSI = round(csi, 4),
    HSS = round(hss, 4)
  )
}

# Cria folds temporais expansivos com embargo de 24h (idêntico às Fases 1 e 1.2).
criar_folds_temporais <- function(n_total, embargo_horas = 24L) {
  tamanhos_pct <- c(0.40, 0.52, 0.64, 0.76, 0.88)
  val_pct      <- 0.12
  folds <- list()

  for (i in seq_along(tamanhos_pct)) {
    fim_tr <- floor(n_total * tamanhos_pct[i])
    ini_va <- fim_tr + embargo_horas + 1L
    fim_va <- if (i < length(tamanhos_pct)) {
      min(n_total, floor(n_total * (tamanhos_pct[i] + val_pct)))
    } else {
      n_total
    }
    if (ini_va <= n_total && ini_va < fim_va) {
      folds[[length(folds) + 1L]] <- list(train = 1:fim_tr, val = ini_va:fim_va)
    }
  }
  folds
}

# Otimiza limiar de probabilidade maximizando F1-Score exclusivamente na CV.
otimizar_limiar_f1 <- function(y_real, y_prob) {
  grade <- seq(0.05, 0.95, by = 0.01)
  melhor_f1 <- -1.0
  melhor_th <- 0.50
  for (th in grade) {
    m <- calcular_metricas_binarias(y_real, as.integer(y_prob >= th))
    if (m$F1_Score > melhor_f1) {
      melhor_f1 <- m$F1_Score
      melhor_th <- th
    }
  }
  melhor_th
}

# Calcula redução percentual relativa a um valor de referência (positivo indica melhoria).
calc_reducao_pct <- function(val_modelo, val_ref) {
  if (is.na(val_ref) || val_ref == 0 || is.na(val_modelo)) return(NA_real_)
  round(((abs(val_ref) - abs(val_modelo)) / abs(val_ref)) * 100.0, 2)
}

# 3. Carga dos Dados e Inferência OOS WRF+MOS (Regressão e Classificação) ----
df_treino <- read_csv(caminho_treino, show_col_types = FALSE)
df_teste  <- read_csv(caminho_teste, show_col_types = FALSE) %>%
  mutate(datetime_hora = floor_date(as.POSIXct(datetime_hora, tz = "UTC"), "hour"))

prep <- preparar_matriz_features(df_treino, df_teste)
n_threads <- max(1L, parallel::detectCores() - 1L)

# 3.1 Modelos de Regressão OOS (Jan-Fev/2026 -> Jun/2026)
t0 <- Sys.time()
fit_ridge_reg <- cv.glmnet(prep$X_tr_std, df_treino$metar_vis_m, alpha = 0)
t_ridge_reg_s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

t0 <- Sys.time()
pred_ridge_oos <- pmax(0, pmin(10000, as.vector(predict(fit_ridge_reg, newx = prep$X_te_std, s = "lambda.min"))))
lat_ridge_100_ms <- (as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000 / nrow(prep$X_te_std)) * 100

t0 <- Sys.time()
dtr_reg <- lgb.Dataset(data = prep$X_tr_mat, label = df_treino$metar_vis_m)
fit_lgb_reg <- lgb.train(
  params = list(
    objective = "regression", metric = "rmse", learning_rate = 0.05,
    num_leaves = 31, seed = 42, verbose = -1, num_threads = n_threads
  ),
  data = dtr_reg, nrounds = 100, verbose = -1
)
t_lgb_reg_s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

t0 <- Sys.time()
pred_lgb_oos <- pmax(0, pmin(10000, predict(fit_lgb_reg, prep$X_te_mat)))
lat_lgb_100_ms <- (as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000 / nrow(prep$X_te_mat)) * 100

# 3.2 Classificadores Binários OOS (is_fog_operational <= 3000 m) com Limiar Calibrado na CV
folds <- criar_folds_temporais(nrow(prep$X_tr_mat), embargo_horas = 24L)
y_tr_bin <- as.integer(df_treino$is_fog_operational)

calibrar_classificador <- function(tipo) {
  oof_probs <- numeric(0)
  oof_y     <- integer(0)
  for (f in folds) {
    X_f_tr  <- prep$X_tr_mat[f$train, , drop = FALSE]
    X_f_val <- prep$X_tr_mat[f$val, , drop = FALSE]
    y_f_tr  <- y_tr_bin[f$train]
    y_f_val <- y_tr_bin[f$val]

    mu_f <- colMeans(X_f_tr)
    sd_f <- apply(X_f_tr, 2, sd)
    sd_f[sd_f == 0] <- 1.0
    X_f_tr_s  <- scale(X_f_tr, center = mu_f, scale = sd_f)
    X_f_val_s <- scale(X_f_val, center = mu_f, scale = sd_f)

    if (tipo == "ridge") {
      n_pos <- sum(y_f_tr == 1L)
      if (n_pos < 3L) {
        fit_f <- glmnet(X_f_tr_s, y_f_tr, family = "binomial", alpha = 0, lambda = 0.01)
        p_f <- as.vector(predict(fit_f, newx = X_f_val_s, type = "response"))
      } else {
        fit_f <- cv.glmnet(X_f_tr_s, y_f_tr, family = "binomial", alpha = 0, nfolds = min(5L, n_pos))
        p_f <- as.vector(predict(fit_f, newx = X_f_val_s, s = "lambda.min", type = "response"))
      }
    } else {
      d_f <- lgb.Dataset(data = X_f_tr, label = y_f_tr)
      fit_f <- lgb.train(
        params = list(
          objective = "binary", metric = "binary_logloss", learning_rate = 0.05,
          num_leaves = 31, seed = 42, verbose = -1, num_threads = n_threads
        ),
        data = d_f, nrounds = 100, verbose = -1
      )
      p_f <- as.numeric(predict(fit_f, X_f_val))
    }
    oof_probs <- c(oof_probs, p_f)
    oof_y     <- c(oof_y, y_f_val)
  }
  th_cv <- otimizar_limiar_f1(oof_y, oof_probs)

  if (tipo == "ridge") {
    fit_full <- cv.glmnet(prep$X_tr_std, y_tr_bin, family = "binomial", alpha = 0, nfolds = 5L)
    prob_oos <- as.vector(predict(fit_full, newx = prep$X_te_std, s = "lambda.min", type = "response"))
  } else {
    d_full <- lgb.Dataset(data = prep$X_tr_mat, label = y_tr_bin)
    fit_full <- lgb.train(
      params = list(
        objective = "binary", metric = "binary_logloss", learning_rate = 0.05,
        num_leaves = 31, seed = 42, verbose = -1, num_threads = n_threads
      ),
      data = d_full, nrounds = 100, verbose = -1
    )
    prob_oos <- as.numeric(predict(fit_full, prep$X_te_mat))
  }
  list(th_cv = th_cv, prob_oos = prob_oos)
}

cls_ridge <- calibrar_classificador("ridge")
cls_lgb   <- calibrar_classificador("lgb")

# Salvar série horária de predições OOS para uso direto no script de gráficos (Part 2)
df_pred_oos <- df_teste %>%
  transmute(
    datetime_hora = format(datetime_hora, "%Y-%m-%dT%H:%M:%SZ"),
    metar_vis_m = metar_vis_m,
    is_fog_operational = is_fog_operational,
    pred_ridge_m = round(pred_ridge_oos, 2),
    pred_lgb_m = round(pred_lgb_oos, 2),
    prob_log_ridge = round(cls_ridge$prob_oos, 6),
    prob_lgb_cls = round(cls_lgb$prob_oos, 6)
  )
write_csv(df_pred_oos, file.path(dir_bench, "predicoes_oos_jun2026.csv"))

# 4. Alinhamento 3-Horário (GFS vs. WRF+MOS vs. METAR, Junho/2026) ----
df_gfs <- read_csv(caminho_gfs, show_col_types = FALSE) %>%
  mutate(datetime_hora = floor_date(as.POSIXct(datetime, tz = "UTC"), "hour")) %>%
  distinct(datetime_hora, .keep_all = TRUE)

df_metar_hr <- read_csv(caminho_metar, show_col_types = FALSE) %>%
  mutate(
    dt_obs = as.POSIXct(datetime, tz = "UTC"),
    datetime_hora = floor_date(dt_obs, "hour")
  ) %>%
  arrange(dt_obs) %>%
  # Preserva a observação sinótica regular (:00 UTC) para comparação instantânea de superfície
  distinct(datetime_hora, .keep_all = TRUE) %>%
  select(
    datetime_hora,
    metar_temp_ar = temp_ar,
    metar_temp_orvalho = temp_orvalho,
    metar_umidade_relativa = umidade_relativa,
    metar_pressao = pressao,
    metar_vel_vento = vel_vento
  )

df_teste_aug <- df_teste %>%
  mutate(
    pred_ridge = pred_ridge_oos,
    pred_lgb = pred_lgb_oos,
    prob_log_ridge = cls_ridge$prob_oos,
    prob_lgb_cls = cls_lgb$prob_oos
  )

df_alinhado_3h <- inner_join(df_teste_aug, df_gfs, by = "datetime_hora") %>%
  inner_join(df_metar_hr, by = "datetime_hora") %>%
  mutate(
    gfs_vis_bruto = vis_sfc,
    gfs_vis_cap10k = pmax(0, pmin(10000, vis_sfc))
  )

message(sprintf(
  "Registros alinhados (3h UTC, Junho/2026): N = %d | Eventos nevoeiro (<=3000m): %d (%.2f%%)",
  nrow(df_alinhado_3h),
  sum(df_alinhado_3h$is_fog_operational == 1L),
  100 * mean(df_alinhado_3h$is_fog_operational == 1L)
))

# 4.1 Tabela de Visibilidade OOS (Regressão + Classificação)
met_gfs_bruto <- calcular_metricas_continuas(df_alinhado_3h$metar_vis_m, df_alinhado_3h$gfs_vis_bruto)
met_gfs_cap   <- calcular_metricas_continuas(df_alinhado_3h$metar_vis_m, df_alinhado_3h$gfs_vis_cap10k)
met_ridge_3h  <- calcular_metricas_continuas(df_alinhado_3h$metar_vis_m, df_alinhado_3h$pred_ridge)
met_lgb_3h    <- calcular_metricas_continuas(df_alinhado_3h$metar_vis_m, df_alinhado_3h$pred_lgb)
met_ridge_1h  <- calcular_metricas_continuas(df_teste_aug$metar_vis_m, df_teste_aug$pred_ridge)
met_lgb_1h    <- calcular_metricas_continuas(df_teste_aug$metar_vis_m, df_teste_aug$pred_lgb)

cls_gfs_3h       <- calcular_metricas_binarias(df_alinhado_3h$is_fog_operational, as.integer(df_alinhado_3h$gfs_vis_bruto <= 3000))
cls_ridge_reg_3h <- calcular_metricas_binarias(df_alinhado_3h$is_fog_operational, as.integer(df_alinhado_3h$pred_ridge <= 3000))
cls_lgb_reg_3h   <- calcular_metricas_binarias(df_alinhado_3h$is_fog_operational, as.integer(df_alinhado_3h$pred_lgb <= 3000))
cls_log_def_3h   <- calcular_metricas_binarias(df_alinhado_3h$is_fog_operational, as.integer(df_alinhado_3h$prob_log_ridge >= 0.50))
cls_log_cv_3h    <- calcular_metricas_binarias(df_alinhado_3h$is_fog_operational, as.integer(df_alinhado_3h$prob_log_ridge >= cls_ridge$th_cv))
cls_lgbc_def_3h  <- calcular_metricas_binarias(df_alinhado_3h$is_fog_operational, as.integer(df_alinhado_3h$prob_lgb_cls >= 0.50))
cls_lgbc_cv_3h   <- calcular_metricas_binarias(df_alinhado_3h$is_fog_operational, as.integer(df_alinhado_3h$prob_lgb_cls >= cls_lgb$th_cv))

montar_linha_roi <- function(secao, alvo, modelo, res_esp, res_temp, m_cont, m_cls = NULL,
                             ref_bruto = NULL, ref_cap = NULL) {
  data.frame(
    Secao = secao,
    Alvo_ou_Variavel = alvo,
    Modelo = modelo,
    Resolucao_Espacial = res_esp,
    Resolucao_Temporal = res_temp,
    N = m_cont$N,
    RMSE = round(m_cont$RMSE, 2),
    MAE = round(m_cont$MAE, 2),
    Bias = round(m_cont$Bias, 2),
    R2 = m_cont$R2,
    Pearson_r = m_cont$Pearson_r,
    Red_Abs_Bias_vs_GFS_Bruto_pct = if (!is.null(ref_bruto)) calc_reducao_pct(m_cont$Bias, ref_bruto$Bias) else NA_real_,
    Red_MAE_vs_GFS_Bruto_pct      = if (!is.null(ref_bruto)) calc_reducao_pct(m_cont$MAE, ref_bruto$MAE) else NA_real_,
    Red_RMSE_vs_GFS_Bruto_pct     = if (!is.null(ref_bruto)) calc_reducao_pct(m_cont$RMSE, ref_bruto$RMSE) else NA_real_,
    Red_Abs_Bias_vs_GFS_10k_pct   = if (!is.null(ref_cap)) calc_reducao_pct(m_cont$Bias, ref_cap$Bias) else NA_real_,
    Red_MAE_vs_GFS_10k_pct        = if (!is.null(ref_cap)) calc_reducao_pct(m_cont$MAE, ref_cap$MAE) else NA_real_,
    Red_RMSE_vs_GFS_10k_pct       = if (!is.null(ref_cap)) calc_reducao_pct(m_cont$RMSE, ref_cap$RMSE) else NA_real_,
    TP = if (!is.null(m_cls)) m_cls$TP else NA_integer_,
    FP = if (!is.null(m_cls)) m_cls$FP else NA_integer_,
    FN = if (!is.null(m_cls)) m_cls$FN else NA_integer_,
    TN = if (!is.null(m_cls)) m_cls$TN else NA_integer_,
    POD = if (!is.null(m_cls)) m_cls$POD else NA_real_,
    FAR = if (!is.null(m_cls)) m_cls$FAR else NA_real_,
    F1_Score = if (!is.null(m_cls)) m_cls$F1_Score else NA_real_,
    CSI = if (!is.null(m_cls)) m_cls$CSI else NA_real_,
    HSS = if (!is.null(m_cls)) m_cls$HSS else NA_real_,
    stringsAsFactors = FALSE
  )
}

na_cont <- function(n_val) list(N = n_val, RMSE = NA_real_, MAE = NA_real_, Bias = NA_real_, R2 = NA_real_, Pearson_r = NA_real_)

linhas_vis <- list(
  montar_linha_roi("Visibilidade_OOS", "metar_vis_m (3h alinhado)", "GFS_Raw_Vis_Bruto", "27 km", "3h",
                   met_gfs_bruto, cls_gfs_3h, met_gfs_bruto, met_gfs_cap),
  montar_linha_roi("Visibilidade_OOS", "metar_vis_m (3h alinhado)", "GFS_Raw_Vis_Teto_10km", "27 km", "3h",
                   met_gfs_cap, cls_gfs_3h, met_gfs_bruto, met_gfs_cap),
  montar_linha_roi("Visibilidade_OOS", "metar_vis_m (3h alinhado)", "WRF_MOS_Ridge", "1 km (d04)", "1h (amostra 3h)",
                   met_ridge_3h, cls_ridge_reg_3h, met_gfs_bruto, met_gfs_cap),
  montar_linha_roi("Visibilidade_OOS", "metar_vis_m (3h alinhado)", "WRF_MOS_LightGBM", "1 km (d04)", "1h (amostra 3h)",
                   met_lgb_3h, cls_lgb_reg_3h, met_gfs_bruto, met_gfs_cap),
  montar_linha_roi("Visibilidade_OOS", "metar_vis_m (1h completo)", "WRF_MOS_Ridge_1h", "1 km (d04)", "1h",
                   met_ridge_1h, NULL, NULL, NULL),
  montar_linha_roi("Visibilidade_OOS", "metar_vis_m (1h completo)", "WRF_MOS_LightGBM_1h", "1 km (d04)", "1h",
                   met_lgb_1h, NULL, NULL, NULL),
  montar_linha_roi("Classificacao_Nevoeiro_OOS", "is_fog_operational <= 3000m (3h)", "WRF_MOS_LogRidge_Default_0.50", "1 km (d04)", "1h (amostra 3h)",
                   na_cont(nrow(df_alinhado_3h)), cls_log_def_3h),
  montar_linha_roi("Classificacao_Nevoeiro_OOS", sprintf("is_fog_operational <= 3000m (3h, th=%.2f)", cls_ridge$th_cv),
                   "WRF_MOS_LogRidge_CV_Tuned", "1 km (d04)", "1h (amostra 3h)",
                   na_cont(nrow(df_alinhado_3h)), cls_log_cv_3h),
  montar_linha_roi("Classificacao_Nevoeiro_OOS", "is_fog_operational <= 3000m (3h)", "WRF_MOS_LightGBM_Cls_Default_0.50", "1 km (d04)", "1h (amostra 3h)",
                   na_cont(nrow(df_alinhado_3h)), cls_lgbc_def_3h),
  montar_linha_roi("Classificacao_Nevoeiro_OOS", sprintf("is_fog_operational <= 3000m (3h, th=%.2f)", cls_lgb$th_cv),
                   "WRF_MOS_LightGBM_Cls_CV_Tuned", "1 km (d04)", "1h (amostra 3h)",
                   na_cont(nrow(df_alinhado_3h)), cls_lgbc_cv_3h)
)

# 4.2 Auditoria de Downscaling de Superfície (30 dias, Junho/2026)
variaveis_sup <- list(
  list(nome = "temp_ar (C)",            obs = "metar_temp_ar",            gfs = "temp_ar",          wrf = "temp_htgl_c"),
  list(nome = "temp_orvalho (C)",       obs = "metar_temp_orvalho",       gfs = "temp_orvalho",     wrf = "dew_point_temperature_htgl"),
  list(nome = "umidade_relativa (0-1)", obs = "metar_umidade_relativa",   gfs = "umidade_relativa", wrf = "wrf_rh_frac"),
  list(nome = "pressao_mslp (hPa)",     obs = "metar_pressao",            gfs = "pressao",          wrf = "mean_sea_level_pressure_eta_model"),
  list(nome = "vel_vento (m/s)",        obs = "metar_vel_vento",          gfs = "vel_vento",        wrf = "wind_speed_10m")
)

df_alinhado_3h <- df_alinhado_3h %>%
  mutate(wrf_rh_frac = relative_humidity_htgl / 100.0)

linhas_sup <- list()
for (v in variaveis_sup) {
  m_gfs <- calcular_metricas_continuas(df_alinhado_3h[[v$obs]], df_alinhado_3h[[v$gfs]])
  m_wrf <- calcular_metricas_continuas(df_alinhado_3h[[v$obs]], df_alinhado_3h[[v$wrf]])

  linhas_sup[[length(linhas_sup) + 1L]] <- montar_linha_roi(
    "Superficie_Downscaling", v$nome, "GFS_0p25", "27 km", "3h",
    m_gfs, NULL, m_gfs, NULL
  )
  linhas_sup[[length(linhas_sup) + 1L]] <- montar_linha_roi(
    "Superficie_Downscaling", v$nome, "WRF_d04", "1 km (d04)", "1h (amostra 3h)",
    m_wrf, NULL, m_gfs, NULL
  )
}

tabela_roi_gfs_vs_wrf <- bind_rows(c(linhas_vis, linhas_sup))
caminho_csv_roi <- file.path(dir_bench, "tabela_roi_gfs_vs_wrf_mos.csv")
write_csv(tabela_roi_gfs_vs_wrf, caminho_csv_roi)
message("Tabela ROI GFS vs WRF+MOS salva em: ", caminho_csv_roi)

# 5. Consolidação de Custos Computacionais, Armazenamento e Razões de ROI ----
# NOTE: tamanhos em bytes (ex.: 14.727.218.832) excedem o limite de inteiro 32-bit do R;
# o handler força leitura como double para evitar NA silencioso.
etapas <- yaml::read_yaml(caminho_etapas, handlers = list(int = function(x) as.numeric(x)))
te <- etapas$tempo_execucao
ta <- etapas$tamanho_arquivos

bytes_to_gb <- function(b) round(as.numeric(b) / 1e9, 6) # 6 casas: preserva a ordem de KB
bytes_to_mb <- function(b) round(as.numeric(b) / 1e6, 4)

tempo_gfs_dl_s   <- as.numeric(te$extracao_dados_gfs)
tempo_gfs_csv_s  <- as.numeric(te$conversao_dados_gfs_para_csv)
tempo_geogrid_s  <- as.numeric(te$geogrid)
tempo_ungrib_s   <- as.numeric(te$ungrib)
tempo_metgrid_s  <- as.numeric(te$metgrid)
tempo_real_s     <- as.numeric(te$real)
tempo_wrf_s      <- as.numeric(te$wrf)
tempo_wrf_csv_s  <- as.numeric(te$convertendo_dados_wrf_para_csv)
tempo_total_24h  <- tempo_gfs_dl_s + tempo_gfs_csv_s + tempo_geogrid_s +
                    tempo_ungrib_s + tempo_metgrid_s + tempo_real_s +
                    tempo_wrf_s + tempo_wrf_csv_s

cores_pipeline <- as.numeric(etapas$cores)
bytes_interm_24h <- sum(as.numeric(c(ta$gfs, ta$ungrib, ta$metgrid, ta$wrfinput, ta$wrfout)))
bytes_csv_24h    <- as.numeric(ta$wrfout_csv)
bytes_csv_30d    <- as.numeric(file.info(caminho_wrfout_csv)$size)
n_linhas_wrfout_30d <- nrow(read_csv(caminho_wrfout_csv, show_col_types = FALSE, col_select = 1))

# Dados de referência do Relatório Parcial (Tabela 6 — Execução única (monolítica) 144h)
tempo_mono_total_s <- 17 * 3600 + 49 * 60 + 10 # 64.150 s (17h 49m 10s)
tempo_mono_wrf_s   <- 16 * 3600 + 48 * 60 + 44.4 # 60.524,4 s (16h 48m 44,4s)
tempo_mono_pre_s   <- tempo_mono_total_s - tempo_mono_wrf_s # 3.625,6 s (demais etapas WPS/real)
gb_mono_disco      <- 70.5 # ~70-71 GB reportados no parcial

# Dados de overhead de ML (medidos nesta execução + benchmark Fase 1)
bench_reg <- read_csv(caminho_bench_reg, show_col_types = FALSE)
tempo_ml_ridge_s <- bench_reg$Tempo_Treino_s[bench_reg$Algoritmo == "Baseline_Ridge_OLS"]
tempo_ml_lgb_s   <- bench_reg$Tempo_Treino_s[bench_reg$Algoritmo == "LightGBM"]
lat_ml_ridge_ms  <- bench_reg$Latencia_100_pts_ms[bench_reg$Algoritmo == "Baseline_Ridge_OLS"]
lat_ml_lgb_ms    <- bench_reg$Latencia_100_pts_ms[bench_reg$Algoritmo == "LightGBM"]

criar_linha_custo <- function(regime, etapa, tempo_s, disco_gb, cores, horizonte_h, obs) {
  pct_24h <- if (regime == "Pipeline_Diario_24h" || etapa == "ML_MOS_Pos_Processamento") {
    round((tempo_s / tempo_total_24h) * 100.0, 4)
  } else {
    NA_real_
  }
  data.frame(
    Regime = regime,
    Etapa = etapa,
    Tempo_s = round(tempo_s, 3),
    Tempo_min = round(tempo_s / 60.0, 2),
    Tempo_h = round(tempo_s / 3600.0, 4),
    Pct_Ciclo_24h = pct_24h,
    Disco_GB = round(disco_gb, 5),
    Disco_MB = round(disco_gb * 1000.0, 3),
    Nucleos_CPU = cores,
    Core_Horas = round((tempo_s / 3600.0) * cores, 2),
    Horizonte_Simulado_h = horizonte_h,
    # Custo normalizado: segundos de parede por hora simulada (comparável entre regimes)
    Tempo_por_Hora_Simulada_s = round(tempo_s / horizonte_h, 2),
    Observacao = obs,
    stringsAsFactors = FALSE
  )
}

tabela_custo <- bind_rows(
  criar_linha_custo("Pipeline_Diario_24h", "01_extracao_dados_gfs", tempo_gfs_dl_s, bytes_to_gb(ta$gfs), 1, 24,
                    "Download GRIB2 GFS 0.25 (f000-f024); limpo apos ciclo"),
  criar_linha_custo("Pipeline_Diario_24h", "02_conversao_gfs_csv", tempo_gfs_csv_s, bytes_to_gb(ta$gfs_csv), 1, 24,
                    "Extracao pontual SBGL via wgrib2"),
  criar_linha_custo("Pipeline_Diario_24h", "03_geogrid", tempo_geogrid_s, bytes_to_gb(ta$geogrid), 1, 24,
                    "Pre-computado uma unica vez (geogrid_rodou=true)"),
  criar_linha_custo("Pipeline_Diario_24h", "04_ungrib", tempo_ungrib_s, bytes_to_gb(ta$ungrib), 1, 24,
                    "Descompactacao GRIB2 para formato intermediario WPS"),
  criar_linha_custo("Pipeline_Diario_24h", "05_metgrid", tempo_metgrid_s, bytes_to_gb(ta$metgrid), 1, 24,
                    "Interpolacao horizontal para grades d01-d04"),
  criar_linha_custo("Pipeline_Diario_24h", "06_real", tempo_real_s, bytes_to_gb(ta$wrfinput), cores_pipeline, 24,
                    "Condicoes iniciais e de contorno WRF (wrfinput/wrfbdy)"),
  criar_linha_custo("Pipeline_Diario_24h", "07_wrf_exe", tempo_wrf_s, bytes_to_gb(ta$wrfout), cores_pipeline, 24,
                    "Integracao fisica WRF-ARW 4 dominios (70 niveis, 6 nucleos)"),
  criar_linha_custo("Pipeline_Diario_24h", "08_wrfout_para_csv", tempo_wrf_csv_s, bytes_to_gb(ta$wrfout_csv), 1, 24,
                    "Extracao SBGL d04 (1 km) em CSV compacto (~10 KB/dia)"),
  criar_linha_custo("Pipeline_Diario_24h", "09_Total_Ciclo_Diario_24h", tempo_total_24h, bytes_to_gb(bytes_csv_24h), cores_pipeline, 24,
                    sprintf("Pico transitorio %.2f GB antes da limpeza automatica; persistido %.1f KB (CSV d04)",
                            bytes_to_gb(bytes_interm_24h), as.numeric(bytes_csv_24h) / 1e3)),
  criar_linha_custo("Pipeline_Diario_30d", "Serie_Completa_Junho_2026_30_ciclos", tempo_total_24h * 30, bytes_to_gb(bytes_csv_30d), cores_pipeline, 30 * 24,
                    sprintf("Estimativa: 30 ciclos x tempo do ciclo registrado em etapas.yaml -> CSV consolidado de %.3f MB (%d linhas horarias apos merge)",
                            bytes_to_mb(bytes_csv_30d), n_linhas_wrfout_30d)),
  criar_linha_custo("Monolitico_Parcial_144h", "01_WPS_e_PrePost_144h", tempo_mono_pre_s, NA_real_, cores_pipeline, 144,
                    "Diferenca entre tempo total (17h49m10s) e wrf.exe (Tabela 6 Parcial); 6 nucleos (confirmado pelo autor)"),
  criar_linha_custo("Monolitico_Parcial_144h", "02_wrf_exe_144h", tempo_mono_wrf_s, NA_real_, cores_pipeline, 144,
                    "Integracao monolitica continua de 144h (16h48m44,4s); 6 nucleos (confirmado pelo autor)"),
  criar_linha_custo("Monolitico_Parcial_144h", "03_Total_Monolitico_144h", tempo_mono_total_s, gb_mono_disco, cores_pipeline, 144,
                    "Uso de disco ~70-71 GB sem limpeza incremental de intermediarios"),
  criar_linha_custo("ML_MOS_Pos_Processamento", "ML_MOS_Ridge_Treino_OOS", tempo_ml_ridge_s, 0.00085, 1, 715,
                    sprintf("Latencia inferencia: %.2f ms/100 pts (< 0.01%% do ciclo WRF)", lat_ml_ridge_ms)),
  criar_linha_custo("ML_MOS_Pos_Processamento", "ML_MOS_LightGBM_Treino_OOS", tempo_ml_lgb_s, 0.00085, n_threads, 715,
                    sprintf("Latencia inferencia: %.2f ms/100 pts (< 0.01%% do ciclo WRF)", lat_ml_lgb_ms))
)

caminho_csv_custo <- file.path(dir_bench, "tabela_custo_computacional.csv")
write_csv(tabela_custo, caminho_csv_custo)
message("Tabela de custo computacional salva em: ", caminho_csv_custo)

# 6. Resumo de Impressão e Portão de Consistência ----
message("\n=== Resumo Executivo — ROI Computacional & GFS vs. WRF+MOS (Junho/2026 OOS) ===")
print(tabela_roi_gfs_vs_wrf %>%
        filter(Secao == "Visibilidade_OOS") %>%
        select(Modelo, N, RMSE, MAE, Bias, Pearson_r,
               Red_Abs_Bias_vs_GFS_Bruto_pct, Red_Abs_Bias_vs_GFS_10k_pct, POD, F1_Score, HSS))

message(sprintf("\n=== Auditoria de Superfície (Junho/2026, N = %d) ===", nrow(df_alinhado_3h)))
print(tabela_roi_gfs_vs_wrf %>%
        filter(Secao == "Superficie_Downscaling") %>%
        select(Alvo_ou_Variavel, Modelo, RMSE, Bias, Pearson_r, Red_RMSE_vs_GFS_Bruto_pct))

message(sprintf(
  "\n[ROI] Ciclo diario 24h: %.1f s (%.2f h) | wrf.exe = %.2f%% | ML MOS = %.4f%% (Ridge) / %.4f%% (LightGBM)",
  tempo_total_24h, tempo_total_24h / 3600,
  100 * tempo_wrf_s / tempo_total_24h,
  100 * tempo_ml_ridge_s / tempo_total_24h,
  100 * tempo_ml_lgb_s / tempo_total_24h
))
message(sprintf(
  "[ROI] Custo por hora simulada: diario %.1f s/h vs monolitico %.1f s/h | Pico de disco transitorio diario %.2f GB vs %.1f GB (monolitico)",
  tempo_total_24h / 24, tempo_mono_total_s / 144, bytes_to_gb(bytes_interm_24h), gb_mono_disco
))
message(sprintf(
  "[ROI] Ganho de resolucao: Temporal 3x (3h -> 1h; ressalva: GFS baixado e 3-horario por escolha do pipeline) | Area espacial 729x (27 km -> 1 km) | Disco persistido: %.3f MB (30d) vs %.1f GB (monolitico 144h)",
  bytes_to_mb(bytes_csv_30d), gb_mono_disco
))
