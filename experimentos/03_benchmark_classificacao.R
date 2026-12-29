# ==============================================================================
# Benchmark de Classificação Binária de Eventos de Nevoeiro
# Modelos: Logistic Regression (Ridge/L2), Random Forest, XGBoost e LightGBM
# Protocolo: Validação Cruzada Temporal Expansiva (5 folds, embargo de 24h)
#            + Teste Cego Out-of-Sample (OOS) em Junho/2026 (SBGL).
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(ranger)
  library(xgboost)
  library(lightgbm)
  library(glmnet)
})

set.seed(42)

# 1. Configurações de Caminhos e Parâmetros ----
caminho_treino <- "datasets/processados/train_cv_wrf_metar_historical.csv"
caminho_teste  <- "datasets/processados/test_sbgl_june2026.csv"
dir_saida      <- "recursos/benchmark"

if (!dir.exists(dir_saida)) {
  dir.create(dir_saida, recursive = TRUE, showWarnings = FALSE)
}

if (!file.exists(caminho_treino)) {
  stop("ERRO: Dataset de treino não encontrado: ", caminho_treino)
}
if (!file.exists(caminho_teste)) {
  stop("ERRO: Dataset de teste não encontrado: ", caminho_teste)
}

message("=== Iniciando Benchmark de Classificação Binária (Fase 1.2 - SPEC-003) ===")
message("Carregando datasets harmonizados...")

df_treino <- read_csv(caminho_treino, show_col_types = FALSE)
df_teste  <- read_csv(caminho_teste, show_col_types = FALSE)

# 2. Verificando "Prevalência" de Classes (Treino vs Teste OOS) ----
# NOTE: Evita problema de categorias diferentes entre treino e teste
logar_prevalencia <- function(df, nome_conjunto) {
  n_tot <- nrow(df)
  n_op  <- sum(df$is_fog_operational == 1, na.rm = TRUE)
  n_sev <- sum(df$is_fog_severe == 1, na.rm = TRUE)
  message(sprintf(
    "[PREVALÊNCIA - %s] N = %d | is_fog_operational (<= 3000 m): %d (%.2f%%) | is_fog_severe (< 1000 m): %d (%.2f%%)",
    nome_conjunto, n_tot,
    n_op, 100 * n_op / n_tot,
    n_sev, 100 * n_sev / n_tot
  ))
  invisible(list(n = n_tot, op = n_op, sev = n_sev))
}

prev_tr <- logar_prevalencia(df_treino, "Treino Jan-Fev/2026")
prev_te <- logar_prevalencia(df_teste,  "Teste Cego Jun/2026")

if (prev_tr$sev < 10) {
  message(sprintf(
    "[AVISO METODOLÓGICO] Alvo secundário 'is_fog_severe' (< 1000 m) possui apenas %d eventos positivos no treino (%.2f%%) e %d no teste (%.2f%%). Amostra insuficiente para 5-fold CV e calibração de limiar; avaliação focada no alvo primário 'is_fog_operational' (<= 3000 m).",
    prev_tr$sev, 100 * prev_tr$sev / prev_tr$n,
    prev_te$sev, 100 * prev_te$sev / prev_te$n
  ))
}

# 3. Definição da Matriz de Features ----
colunas_meta <- c("datetime_hora", "datetime", "time_local", "is_fog_severe", "is_fog_operational", "metar_vis_m")
features_candidatas <- setdiff(names(df_treino), colunas_meta)

features_validas <- features_candidatas[sapply(df_treino[features_candidatas], function(col) {
  is.numeric(col) && sum(!is.na(col)) > 0 && var(col, na.rm = TRUE) > 1e-7
})]

message(sprintf("Total de features selecionadas: %d preditores atmosféricos.", length(features_validas)))

X_treino_df <- df_treino[, features_validas]
y_treino    <- as.integer(df_treino$is_fog_operational)

X_teste_df  <- df_teste[, features_validas]
y_teste     <- as.integer(df_teste$is_fog_operational)

# Imputação estrita baseada exclusivamente na mediana do treino (anti-leakage)
mediana_treino <- sapply(X_treino_df, median, na.rm = TRUE)
for (col in features_validas) {
  val_med <- mediana_treino[col]
  X_treino_df[[col]][is.na(X_treino_df[[col]])] <- val_med
  X_teste_df[[col]][is.na(X_teste_df[[col]])]   <- val_med
}

X_treino_mat <- as.matrix(X_treino_df)
X_teste_mat  <- as.matrix(X_teste_df)

# Padronização Z-score com parâmetros obtidos EXCLUSIVAMENTE do treino
media_treino  <- colMeans(X_treino_mat)
desvio_treino <- apply(X_treino_mat, 2, sd)
desvio_treino[desvio_treino == 0] <- 1.0

X_treino_padronizado <- scale(X_treino_mat, center = media_treino, scale = desvio_treino)
X_teste_padronizado  <- scale(X_teste_mat, center = media_treino, scale = desvio_treino)

# 4. Funções Auxiliares de Métricas de Classificação (Base R) ----
calcular_roc_auc <- function(y_real, y_prob) {
  pos <- y_prob[y_real == 1]
  neg <- y_prob[y_real == 0]
  n_pos <- length(pos)
  n_neg <- length(neg)
  if (n_pos == 0 || n_neg == 0) return(NA_real_)
  ranks <- rank(c(pos, neg), ties.method = "average")
  auc <- (sum(ranks[seq_len(n_pos)]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
  as.numeric(auc)
}

calcular_pr_auc <- function(y_real, y_prob) {
  n_pos <- sum(y_real == 1)
  if (n_pos == 0 || sum(y_real == 0) == 0) return(NA_real_)
  ord <- order(y_prob, decreasing = TRUE)
  y_ord <- y_real[ord]
  tp_cum <- cumsum(y_ord == 1)
  fp_cum <- cumsum(y_ord == 0)
  prec <- tp_cum / (tp_cum + fp_cum)
  rec  <- tp_cum / n_pos
  # Integração trapezoidal com ponto inicial (recall = 0, precision = 1)
  rec_ext  <- c(0, rec)
  prec_ext <- c(1, prec)
  sum(diff(rec_ext) * (prec_ext[-1] + prec_ext[-length(prec_ext)]) / 2)
}

calcular_metricas_classificacao <- function(y_real, y_prob, threshold = 0.50) {
  y_pred <- ifelse(y_prob >= threshold, 1L, 0L)

  TP <- sum(y_pred == 1L & y_real == 1L)
  FP <- sum(y_pred == 1L & y_real == 0L)
  FN <- sum(y_pred == 0L & y_real == 1L)
  TN <- sum(y_pred == 0L & y_real == 0L)
  N  <- TP + FP + FN + TN

  acc <- if (N > 0) (TP + TN) / N else NA_real_
  prec <- if ((TP + FP) > 0) TP / (TP + FP) else 0.0
  rec  <- if ((TP + FN) > 0) TP / (TP + FN) else 0.0
  far  <- if ((TP + FP) > 0) FP / (TP + FP) else 0.0
  f1   <- if ((prec + rec) > 0) 2 * prec * rec / (prec + rec) else 0.0
  csi  <- if ((TP + FP + FN) > 0) TP / (TP + FP + FN) else 0.0

  denom_hss <- as.numeric(TP + FN) * as.numeric(FN + TN) + as.numeric(TP + FP) * as.numeric(FP + TN)
  hss <- if (denom_hss > 0) {
    2 * (as.numeric(TP) * as.numeric(TN) - as.numeric(FP) * as.numeric(FN)) / denom_hss
  } else {
    0.0
  }

  roc_auc <- calcular_roc_auc(y_real, y_prob)
  pr_auc  <- calcular_pr_auc(y_real, y_prob)

  list(
    TP = TP, FP = FP, FN = FN, TN = TN,
    Accuracy  = round(acc, 4),
    Precision = round(prec, 4),
    Recall_POD = round(rec, 4),
    FAR       = round(far, 4),
    F1_Score  = round(f1, 4),
    CSI       = round(csi, 4),
    HSS       = round(hss, 4),
    ROC_AUC   = round(roc_auc, 4),
    PR_AUC    = round(pr_auc, 4)
  )
}

otimizar_limiar_cv <- function(y_real, y_prob) {
  grid <- seq(0.05, 0.95, by = 0.01)
  melhor_f1 <- -1
  melhor_th <- 0.50
  for (th in grid) {
    m <- calcular_metricas_classificacao(y_real, y_prob, threshold = th)
    if (m$F1_Score > melhor_f1) {
      melhor_f1 <- m$F1_Score
      melhor_th <- th
    }
  }
  melhor_th
}

# 5. Configuração da Validação Cruzada Temporal Expansiva (5-Fold com Embargo de 24h) ----
n_total <- nrow(X_treino_mat)
tamanhos_treino_pct <- c(0.40, 0.52, 0.64, 0.76, 0.88)
tamanho_val_pct     <- 0.12
embargo_horas       <- 24

folds <- list()
for (i in seq_along(tamanhos_treino_pct)) {
  idx_fim_treino <- floor(n_total * tamanhos_treino_pct[i])
  idx_ini_treino <- 1

  idx_ini_val <- idx_fim_treino + embargo_horas + 1
  idx_fim_val <- if (i < length(tamanhos_treino_pct)) {
    min(n_total, floor(n_total * (tamanhos_treino_pct[i] + tamanho_val_pct)))
  } else {
    n_total
  }

  if (idx_ini_val <= n_total && idx_ini_val < idx_fim_val) {
    folds[[i]] <- list(
      train = idx_ini_treino:idx_fim_treino,
      val   = idx_ini_val:idx_fim_val
    )
    message(sprintf(
      "  Fold %d: Treino [1..%d] (pos=%d) | Embargo 24h | Val [%d..%d] (pos=%d)",
      i, idx_fim_treino, sum(y_treino[idx_ini_treino:idx_fim_treino]),
      idx_ini_val, idx_fim_val, sum(y_treino[idx_ini_val:idx_fim_val])
    ))
  }
}

# 6. Função de Treino/Predição por Modelo ----
treinar_e_prever_prob <- function(modelo_nome, X_tr_raw, X_tr_std, y_tr, X_ev_raw, X_ev_std) {
  p_features <- ncol(X_tr_raw)
  n_threads  <- max(1L, parallel::detectCores() - 1L)

  if (modelo_nome == "Baseline_Logistic_Ridge") {
    # Fallback seguro se houver poucos positivos no fold para CV interna do glmnet
    n_pos <- sum(y_tr == 1)
    if (n_pos < 3) {
      fit <- glmnet(X_tr_std, y_tr, family = "binomial", alpha = 0, lambda = 0.01)
      prob <- as.vector(predict(fit, newx = X_ev_std, type = "response"))
    } else {
      nfolds_int <- min(5L, n_pos)
      fit <- cv.glmnet(X_tr_std, y_tr, family = "binomial", alpha = 0, nfolds = nfolds_int)
      prob <- as.vector(predict(fit, newx = X_ev_std, s = "lambda.min", type = "response"))
    }
    return(list(fit = fit, prob = prob))

  } else if (modelo_nome == "Random_Forest") {
    df_tr <- as.data.frame(X_tr_raw)
    df_tr$target <- factor(y_tr, levels = c(0, 1))
    fit <- ranger(
      formula = target ~ .,
      data = df_tr,
      probability = TRUE,
      num.trees = 500,
      mtry = max(1, floor(sqrt(p_features))),
      seed = 42,
      num.threads = n_threads
    )
    preds <- predict(fit, data = as.data.frame(X_ev_raw))$predictions
    prob  <- if ("1" %in% colnames(preds)) as.numeric(preds[, "1"]) else rep(0.0, nrow(X_ev_raw))
    return(list(fit = fit, prob = prob))

  } else if (modelo_nome == "XGBoost") {
    dtr <- xgb.DMatrix(data = X_tr_raw, label = y_tr)
    dev <- xgb.DMatrix(data = X_ev_raw)
    params <- list(
      max_depth = 6,
      eta = 0.05,
      tree_method = "hist",
      objective = "binary:logistic",
      eval_metric = "logloss",
      nthread = n_threads
    )
    fit <- xgb.train(params = params, data = dtr, nrounds = 100, verbose = 0)
    prob <- as.numeric(predict(fit, dev))
    return(list(fit = fit, prob = prob))

  } else if (modelo_nome == "LightGBM") {
    dtr <- lgb.Dataset(data = X_tr_raw, label = y_tr)
    params <- list(
      objective = "binary",
      metric = "binary_logloss",
      learning_rate = 0.05,
      num_leaves = 31,
      seed = 42,
      verbose = -1,
      num_threads = n_threads
    )
    fit <- lgb.train(params = params, data = dtr, nrounds = 100, verbose = -1)
    prob <- as.numeric(predict(fit, X_ev_raw))
    return(list(fit = fit, prob = prob))
  }
}

# 7. Execução do Benchmark: CV + OOS (Limiar 0.50 e Limiar Otimizado na CV) ----
modelos <- c("Baseline_Logistic_Ridge", "Random_Forest", "XGBoost", "LightGBM")
tabela_final <- data.frame()
tabela_probs <- data.frame()

for (m in modelos) {
  message(sprintf("\n--- Avaliando %s ---", m))

  # 7.1 Validação Cruzada Temporal (probabilidades OOF concatenadas)
  oof_probs <- numeric(0)
  oof_y     <- integer(0)

  for (f in seq_along(folds)) {
    tr_idx  <- folds[[f]]$train
    val_idx <- folds[[f]]$val

    X_f_tr  <- X_treino_mat[tr_idx, , drop = FALSE]
    y_f_tr  <- y_treino[tr_idx]
    X_f_val <- X_treino_mat[val_idx, , drop = FALSE]
    y_f_val <- y_treino[val_idx]

    # Padronização interna estrita por fold
    mu_f <- colMeans(X_f_tr)
    sd_f <- apply(X_f_tr, 2, sd)
    sd_f[sd_f == 0] <- 1.0
    X_f_tr_std  <- scale(X_f_tr, center = mu_f, scale = sd_f)
    X_f_val_std <- scale(X_f_val, center = mu_f, scale = sd_f)

    res_f <- treinar_e_prever_prob(m, X_f_tr, X_f_tr_std, y_f_tr, X_f_val, X_f_val_std)
    oof_probs <- c(oof_probs, res_f$prob)
    oof_y     <- c(oof_y, y_f_val)
  }

  # Calibração de limiar exclusivamente nas probabilidades OOF da CV (nunca no teste!)
  th_cv_otimo <- otimizar_limiar_cv(oof_y, oof_probs)
  message(sprintf("  Limiar ótimo na CV (max F1): %.2f", th_cv_otimo))

  # 7.2 Treino Completo em Jan-Fev/2026 e Inferência no Teste Cego Junho/2026
  gc(verbose = FALSE)
  t_inicio <- Sys.time()
  res_full_tr <- treinar_e_prever_prob(
    m, X_treino_mat, X_treino_padronizado, y_treino,
    X_treino_mat, X_treino_padronizado
  )
  t_fim <- Sys.time()

  # Medição de latência de inferência no conjunto completo (treino + teste)
  t_inf_ini <- Sys.time()
  if (m == "Baseline_Logistic_Ridge") {
    prob_teste <- as.vector(predict(res_full_tr$fit, newx = X_teste_padronizado, s = "lambda.min", type = "response"))
  } else if (m == "Random_Forest") {
    preds_te   <- predict(res_full_tr$fit, data = as.data.frame(X_teste_mat))$predictions
    prob_teste <- if ("1" %in% colnames(preds_te)) as.numeric(preds_te[, "1"]) else rep(0.0, nrow(X_teste_mat))
  } else if (m == "XGBoost") {
    prob_teste <- as.numeric(predict(res_full_tr$fit, xgb.DMatrix(data = X_teste_mat)))
  } else if (m == "LightGBM") {
    prob_teste <- as.numeric(predict(res_full_tr$fit, X_teste_mat))
  }
  t_inf_fim <- Sys.time()

  tabela_probs <- rbind(tabela_probs, data.frame(
    datetime_hora = df_teste$datetime_hora, Algoritmo = m,
    y = y_teste, prob = prob_teste, Limiar_CV = th_cv_otimo
  ))

  duracao_treino_seg <- as.numeric(difftime(t_fim, t_inicio, units = "secs"))
  latencia_total_ms  <- as.numeric(difftime(t_inf_fim, t_inf_ini, units = "secs")) * 1000
  latencia_100_ms    <- (latencia_total_ms / nrow(X_teste_mat)) * 100

  # Avaliação para ambos os regimes de limiar: 0.50 (padrão) e th_cv_otimo (CV-tuned)
  limiares_eval <- list(
    list(nome = "Default_0.50", valor = 0.50),
    list(nome = "CV_Tuned_F1",  valor = th_cv_otimo)
  )

  for (lim in limiares_eval) {
    met_cv  <- calcular_metricas_classificacao(oof_y, oof_probs, threshold = lim$valor)
    met_oos <- calcular_metricas_classificacao(y_teste, prob_teste, threshold = lim$valor)

    linha <- data.frame(
      Algoritmo = m,
      Alvo = "is_fog_operational",
      Regime_Limiar = lim$nome,
      Limiar = lim$valor,
      CV_TP = met_cv$TP,
      CV_FP = met_cv$FP,
      CV_FN = met_cv$FN,
      CV_TN = met_cv$TN,
      CV_Accuracy = met_cv$Accuracy,
      CV_Precision = met_cv$Precision,
      CV_Recall_POD = met_cv$Recall_POD,
      CV_FAR = met_cv$FAR,
      CV_F1 = met_cv$F1_Score,
      CV_CSI = met_cv$CSI,
      CV_HSS = met_cv$HSS,
      CV_ROC_AUC = met_cv$ROC_AUC,
      CV_PR_AUC = met_cv$PR_AUC,
      OOS_TP = met_oos$TP,
      OOS_FP = met_oos$FP,
      OOS_FN = met_oos$FN,
      OOS_TN = met_oos$TN,
      OOS_Accuracy = met_oos$Accuracy,
      OOS_Precision = met_oos$Precision,
      OOS_Recall_POD = met_oos$Recall_POD,
      OOS_FAR = met_oos$FAR,
      OOS_F1 = met_oos$F1_Score,
      OOS_CSI = met_oos$CSI,
      OOS_HSS = met_oos$HSS,
      OOS_ROC_AUC = met_oos$ROC_AUC,
      OOS_PR_AUC = met_oos$PR_AUC,
      Tempo_Treino_s = round(duracao_treino_seg, 3),
      Latencia_100_pts_ms = round(latencia_100_ms, 2)
    )
    tabela_final <- rbind(tabela_final, linha)
  }
}

# 8. Exportação dos Resultados ----
write_csv(tabela_probs, file.path(dir_saida, "predicoes_classificacao_oos_jun2026.csv"))

caminho_csv <- file.path(dir_saida, "tabela_benchmark_classificacao.csv")
write_csv(tabela_final, caminho_csv)
message(sprintf("\nTabela de benchmark de classificação salva em: %s", caminho_csv))

print(tabela_final %>% select(
  Algoritmo, Regime_Limiar, Limiar,
  OOS_TP, OOS_FP, OOS_FN, OOS_TN,
  OOS_Precision, OOS_Recall_POD, OOS_FAR, OOS_F1, OOS_CSI, OOS_HSS, OOS_ROC_AUC, OOS_PR_AUC
))
