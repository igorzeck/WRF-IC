# ==============================================================================
# Validacao Justa Intra-Regime (Apenas Junho/2026 - Pipeline Diaria WRF d04)
# Expanding Window CV interna com embargo de 24h.
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(lubridate)
  library(ranger)
  library(xgboost)
  library(lightgbm)
  library(glmnet)
})

set.seed(42)

# 1. Configuracoes de Caminhos e Parametros ----
caminho_junho  <- "datasets/processados/test_sbgl_june2026.csv"
dir_saida      <- "recursos/benchmark"
prop_treino    <- 0.60
embargo_horas  <- 24L

if (!dir.exists(dir_saida)) {
  dir.create(dir_saida, recursive = TRUE, showWarnings = FALSE)
}
if (!file.exists(caminho_junho)) {
  stop("ERRO: Dataset homogeneo de junho nao encontrado: ", caminho_junho)
}

message("=== Validacao Justa Intra-Regime: Junho/2026 (Pipeline Diaria) ===")
df <- read_csv(caminho_junho, show_col_types = FALSE) %>%
  arrange(datetime_hora)

n_total <- nrow(df)
idx_fim_treino <- floor(n_total * prop_treino)
idx_ini_teste  <- idx_fim_treino + embargo_horas + 1L

if (idx_ini_teste >= n_total) {
  stop("ERRO: Embargo e proporcao de treino deixam o conjunto de teste vazio.")
}

df_treino <- df[seq_len(idx_fim_treino), ]
df_teste  <- df[idx_ini_teste:n_total, ]

# Log temporal e prevalencia de classes
logar_bloco <- function(d, nome) {
  n_op  <- sum(d$is_fog_operational == 1, na.rm = TRUE)
  n_sev <- sum(d$is_fog_severe == 1, na.rm = TRUE)
  message(sprintf(
    "[%s] N = %d | %s -> %s | op (<=3000 m): %d (%.2f%%) | sev (<1000 m): %d (%.2f%%)",
    nome, nrow(d),
    format(min(d$datetime_hora), "%Y-%m-%d %HZ"),
    format(max(d$datetime_hora), "%Y-%m-%d %HZ"),
    n_op, 100 * n_op / nrow(d),
    n_sev, 100 * n_sev / nrow(d)
  ))
}

logar_bloco(df_treino, "TREINO")
logar_bloco(df_teste,  "TESTE ")
message(sprintf("[EMBARGO] %d horas descartadas entre treino e teste.", embargo_horas))

# 2. Selecao de Features e Pre-processamento Anti-Leakage ----
colunas_meta <- c("datetime_hora", "datetime", "time_local", "is_fog_severe", "is_fog_operational", "metar_vis_m")
features_candidatas <- setdiff(names(df_treino), colunas_meta)

features_validas <- features_candidatas[sapply(df_treino[features_candidatas], function(col) {
  is.numeric(col) && sum(!is.na(col)) > 0 && var(col, na.rm = TRUE) > 1e-7
})]

message(sprintf("Features validas (selecionadas apenas no treino): %d", length(features_validas)))

X_treino_df <- df_treino[, features_validas]
X_teste_df  <- df_teste[, features_validas]

mediana_treino <- sapply(X_treino_df, median, na.rm = TRUE)
for (col in features_validas) {
  val_med <- mediana_treino[col]
  X_treino_df[[col]][is.na(X_treino_df[[col]])] <- val_med
  X_teste_df[[col]][is.na(X_teste_df[[col]])]   <- val_med
}

X_treino_mat <- as.matrix(X_treino_df)
X_teste_mat  <- as.matrix(X_teste_df)

media_treino  <- colMeans(X_treino_mat)
desvio_treino <- apply(X_treino_mat, 2, sd)
desvio_treino[desvio_treino == 0] <- 1.0

X_treino_pad <- scale(X_treino_mat, center = media_treino, scale = desvio_treino)
X_teste_pad  <- scale(X_teste_mat, center = media_treino, scale = desvio_treino)

y_treino_reg <- df_treino$metar_vis_m
y_teste_reg  <- df_teste$metar_vis_m
y_treino_cls <- as.integer(df_treino$is_fog_operational)
y_teste_cls  <- as.integer(df_teste$is_fog_operational)

# 3. Funcoes de Metricas ----
metricas_reg <- function(y_real, y_pred, modelo, conj) {
  y_pred_trunc <- pmax(0, pmin(10000, y_pred))
  res <- y_pred_trunc - y_real
  rmse <- sqrt(mean(res^2))
  mae  <- mean(abs(res))
  bias <- mean(res)
  r    <- suppressWarnings(cor(y_real, y_pred_trunc))
  ss_res <- sum(res^2)
  ss_tot <- sum((y_real - mean(y_real))^2)
  r2 <- if (ss_tot > 0) 1.0 - (ss_res / ss_tot) else NA_real_
  data.frame(
    Conjunto = conj, Modelo = modelo,
    RMSE = round(rmse, 2), MAE = round(mae, 2), Bias = round(bias, 2),
    R2 = round(r2, 4), Pearson_r = round(r, 4)
  )
}

calcular_roc_auc <- function(y_real, y_prob) {
  pos <- y_prob[y_real == 1L]; neg <- y_prob[y_real == 0L]
  if (length(pos) == 0 || length(neg) == 0) return(NA_real_)
  ranks <- rank(c(pos, neg), ties.method = "average")
  as.numeric((sum(ranks[seq_along(pos)]) - length(pos) * (length(pos) + 1) / 2) / (length(pos) * length(neg)))
}

calcular_pr_auc <- function(y_real, y_prob) {
  n_pos <- sum(y_real == 1L)
  if (n_pos == 0 || sum(y_real == 0L) == 0) return(NA_real_)
  ord <- order(y_prob, decreasing = TRUE)
  y_ord <- y_real[ord]
  tp_cum <- cumsum(y_ord == 1L); fp_cum <- cumsum(y_ord == 0L)
  prec <- tp_cum / (tp_cum + fp_cum); rec <- tp_cum / n_pos
  rec_ext <- c(0, rec); prec_ext <- c(1, prec)
  sum(diff(rec_ext) * (prec_ext[-1] + prec_ext[-length(prec_ext)]) / 2)
}

metricas_cls <- function(y_real, y_prob, th, modelo, tipo_th) {
  y_pred <- ifelse(y_prob >= th, 1L, 0L)
  TP <- sum(y_pred == 1L & y_real == 1L)
  FP <- sum(y_pred == 1L & y_real == 0L)
  FN <- sum(y_pred == 0L & y_real == 1L)
  TN <- sum(y_pred == 0L & y_real == 0L)
  pod <- if ((TP + FN) > 0) TP / (TP + FN) else 0
  far <- if ((TP + FP) > 0) FP / (TP + FP) else 0
  f1  <- if ((2 * TP + FP + FN) > 0) 2 * TP / (2 * TP + FP + FN) else 0
  csi <- if ((TP + FP + FN) > 0) TP / (TP + FP + FN) else 0
  denom_hss <- (TP + FN) * (FN + TN) + (TP + FP) * (FP + TN)
  hss <- if (denom_hss > 0) 2 * (TP * TN - FN * FP) / denom_hss else 0
  data.frame(
    Modelo = modelo, Tipo_Limiar = tipo_th, Limiar = round(th, 2),
    TP = TP, FP = FP, FN = FN, TN = TN,
    POD = round(pod, 4), FAR = round(far, 4), F1 = round(f1, 4),
    CSI = round(csi, 4), HSS = round(hss, 4),
    ROC_AUC = round(calcular_roc_auc(y_real, y_prob), 4),
    PR_AUC  = round(calcular_pr_auc(y_real, y_prob), 4)
  )
}

melhor_limiar_f1 <- function(y_real, y_prob) {
  grade <- seq(0.05, 0.90, by = 0.05)
  melhor_th <- 0.50; melhor_f1 <- -1
  for (th in grade) {
    m <- metricas_cls(y_real, y_prob, th, "", "")
    if (m$F1 > melhor_f1) {
      melhor_f1 <- m$F1
      melhor_th <- th
    }
  }
  melhor_th
}

# 4. Expanding Window CV Interna no Treino (5 folds, embargo 24 h) ----
criar_folds_temporais <- function(n_obs, embargo_h, pcts = c(0.40, 0.52, 0.64, 0.76, 0.88), tam_val_pct = 0.12) {
  fls <- list()
  for (i in seq_along(pcts)) {
    fim_tr  <- floor(n_obs * pcts[i])
    ini_val <- fim_tr + embargo_h + 1L
    fim_val <- if (i < length(pcts)) min(n_obs, floor(n_obs * (pcts[i] + tam_val_pct))) else n_obs
    if (fim_tr > 10L && ini_val < fim_val) {
      fls[[length(fls) + 1L]] <- list(train = seq_len(fim_tr), val = ini_val:fim_val)
    }
  }
  fls
}

# Selecao de lambda para glmnet usando folds temporais expansivos com embargo
ajustar_ridge_temporal <- function(X, y, folds_cv, family = "gaussian") {
  fit_base <- glmnet(X, y, alpha = 0, family = family)
  lambdas <- fit_base$lambda
  n_lam <- length(lambdas)

  soma_loss <- numeric(n_lam)
  soma_peso <- 0
  n_folds_ok <- 0L

  for (fl in folds_cv) {
    it <- fl$train; iv <- fl$val
    if (family == "binomial" && (length(unique(y[it])) < 2L || min(table(y[it])) < 2L)) next
    if (length(iv) < 2L) next

    fit_f <- suppressWarnings(
      glmnet(X[it, , drop = FALSE], y[it], alpha = 0, family = family, lambda = lambdas)
    )
    pred_v <- predict(fit_f, newx = X[iv, , drop = FALSE], s = lambdas, type = if (family == "binomial") "response" else "link")
    if (ncol(pred_v) != n_lam) next

    if (family == "gaussian") {
      loss_f <- colMeans((pred_v - y[iv])^2)
    } else {
      eps <- 1e-15
      p_clip <- pmin(pmax(pred_v, eps), 1 - eps)
      loss_f <- -colMeans(y[iv] * log(p_clip) + (1 - y[iv]) * log(1 - p_clip))
    }

    peso <- length(iv)
    soma_loss <- soma_loss + peso * loss_f
    soma_peso <- soma_peso + peso
    n_folds_ok <- n_folds_ok + 1L
  }

  if (soma_peso == 0) {
    message("Aviso: nenhum fold temporal valido para ajuste do Ridge (classe minoritaria < 2); usando lambda mediano.")
    return(list(modelo = fit_base, lambda_min = median(lambdas), n_folds_ok = 0L))
  }

  loss_medio <- soma_loss / soma_peso
  lam_min <- lambdas[which.min(loss_medio)]
  list(modelo = fit_base, lambda_min = lam_min, n_folds_ok = n_folds_ok)
}

n_tr <- nrow(X_treino_mat)
folds <- criar_folds_temporais(n_tr, embargo_horas)
message(sprintf("CV interna criada com %d folds expansivos (embargo 24 h).", length(folds)))

# 5. Parte A - Regressao (metar_vis_m) ----
message("\n--- Parte A: Regressao de Visibilidade (Junho -> Junho) ---")
res_reg <- list()

# Ridge (lambda ajustado via CV temporal expansiva com embargo de 24 h)
fit_ridge_cv <- ajustar_ridge_temporal(X_treino_pad, y_treino_reg, folds, family = "gaussian")
lam_reg <- fit_ridge_cv$lambda_min
message(sprintf("Ridge regressao - lambda.min (CV temporal 24h): %.4f", lam_reg))
pred_tr_ridge <- as.numeric(predict(fit_ridge_cv$modelo, X_treino_pad, s = lam_reg))
pred_te_ridge <- as.numeric(predict(fit_ridge_cv$modelo, X_teste_pad,  s = lam_reg))
res_reg[[1]] <- metricas_reg(y_treino_reg, pred_tr_ridge, "Baseline_Ridge_OLS", "Treino")
res_reg[[2]] <- metricas_reg(y_teste_reg,  pred_te_ridge, "Baseline_Ridge_OLS", "Teste_Junho")

# Random Forest (ranger)
df_rf_tr <- as.data.frame(X_treino_mat); df_rf_tr$y <- y_treino_reg
df_rf_te <- as.data.frame(X_teste_mat)
fit_rf <- ranger(y ~ ., data = df_rf_tr, num.trees = 300, seed = 42)
res_reg[[3]] <- metricas_reg(y_treino_reg, fit_rf$predictions, "Random_Forest", "Treino_OOB")
res_reg[[4]] <- metricas_reg(y_teste_reg,  predict(fit_rf, df_rf_te)$predictions, "Random_Forest", "Teste_Junho")

# XGBoost
dtr_xgb <- xgb.DMatrix(X_treino_mat, label = y_treino_reg)
dte_xgb <- xgb.DMatrix(X_teste_mat)
params_xgb_reg <- list(objective = "reg:squarederror", eval_metric = "rmse",
                       eta = 0.05, max_depth = 4, subsample = 0.8, colsample_bytree = 0.8)
fit_xgb <- xgb.train(params = params_xgb_reg, data = dtr_xgb, nrounds = 150, verbose = 0)
res_reg[[5]] <- metricas_reg(y_treino_reg, predict(fit_xgb, dtr_xgb), "XGBoost", "Treino")
res_reg[[6]] <- metricas_reg(y_teste_reg,  predict(fit_xgb, dte_xgb), "XGBoost", "Teste_Junho")

# LightGBM
dtr_lgb <- lgb.Dataset(X_treino_mat, label = y_treino_reg)
params_lgb_reg <- list(objective = "regression", metric = "rmse",
                       learning_rate = 0.05, num_leaves = 15, min_data_in_leaf = 10,
                       feature_pre_filter = FALSE)
fit_lgb <- lgb.train(params = params_lgb_reg, data = dtr_lgb, nrounds = 150, verbose = -1)
res_reg[[7]] <- metricas_reg(y_treino_reg, predict(fit_lgb, X_treino_mat), "LightGBM", "Treino")
res_reg[[8]] <- metricas_reg(y_teste_reg,  predict(fit_lgb, X_teste_mat),  "LightGBM", "Teste_Junho")

tab_reg <- bind_rows(res_reg)
print(tab_reg)
write_csv(tab_reg, file.path(dir_saida, "06_junho_homogeneo_regressao.csv"))

# 6. Parte B - Classificacao Binaria (is_fog_operational <= 3000 m) ----
message("\n--- Parte B: Classificacao Binaria (Junho -> Junho) ---")
modelos_cls <- c("Logistic_Ridge", "Random_Forest", "XGBoost", "LightGBM")
oof_y <- list(); oof_p <- list()
for (m in modelos_cls) { oof_y[[m]] <- c(); oof_p[[m]] <- c() }

# Coleta de predicoes OOF na CV interna para calibrar limiar sem leakage
for (fl in folds) {
  it <- fl$train; iv <- fl$val
  if (length(unique(y_treino_cls[it])) < 2L) next

  # Logistic Ridge (CV temporal interna aninhada com embargo de 24 h)
  folds_int <- criar_folds_temporais(length(it), embargo_horas, pcts = c(0.45, 0.65, 0.80), tam_val_pct = 0.20)
  f_lr <- ajustar_ridge_temporal(X_treino_pad[it, , drop = FALSE], y_treino_cls[it], folds_int, family = "binomial")
  message(sprintf("  Fold externo (n_tr=%d, pos=%d): %d/%d folds internos validos (lambda=%.4f)",
                  length(it), sum(y_treino_cls[it] == 1L), f_lr$n_folds_ok, length(folds_int), f_lr$lambda_min))
  oof_p[["Logistic_Ridge"]] <- c(oof_p[["Logistic_Ridge"]], as.numeric(predict(f_lr$modelo, X_treino_pad[iv, , drop = FALSE], s = f_lr$lambda_min, type = "response")))
  oof_y[["Logistic_Ridge"]] <- c(oof_y[["Logistic_Ridge"]], y_treino_cls[iv])

  # Random Forest
  dt_f <- as.data.frame(X_treino_mat[it, ]); dt_f$y <- as.factor(y_treino_cls[it])
  f_rf <- ranger(y ~ ., data = dt_f, num.trees = 300, probability = TRUE, seed = 42)
  p_rf <- predict(f_rf, as.data.frame(X_treino_mat[iv, ]))$predictions[, "1"]
  oof_p[["Random_Forest"]] <- c(oof_p[["Random_Forest"]], p_rf)
  oof_y[["Random_Forest"]] <- c(oof_y[["Random_Forest"]], y_treino_cls[iv])

  # XGBoost
  d_it <- xgb.DMatrix(X_treino_mat[it, ], label = y_treino_cls[it])
  d_iv <- xgb.DMatrix(X_treino_mat[iv, ])
  pos_w <- max(1, sum(y_treino_cls[it] == 0L) / max(1, sum(y_treino_cls[it] == 1L)))
  f_xgb <- xgb.train(
    params = list(objective = "binary:logistic", eval_metric = "logloss",
                  eta = 0.05, max_depth = 3, subsample = 0.8, colsample_bytree = 0.8,
                  scale_pos_weight = pos_w),
    data = d_it, nrounds = 100, verbose = 0
  )
  oof_p[["XGBoost"]] <- c(oof_p[["XGBoost"]], predict(f_xgb, d_iv))
  oof_y[["XGBoost"]] <- c(oof_y[["XGBoost"]], y_treino_cls[iv])

  # LightGBM
  dl_it <- lgb.Dataset(X_treino_mat[it, ], label = y_treino_cls[it])
  f_lgb <- lgb.train(
    params = list(objective = "binary", metric = "binary_logloss",
                  learning_rate = 0.05, num_leaves = 15, min_data_in_leaf = 10,
                  scale_pos_weight = pos_w, feature_pre_filter = FALSE),
    data = dl_it, nrounds = 100, verbose = -1
  )
  oof_p[["LightGBM"]] <- c(oof_p[["LightGBM"]], predict(f_lgb, X_treino_mat[iv, ]))
  oof_y[["LightGBM"]] <- c(oof_y[["LightGBM"]], y_treino_cls[iv])
}

# Ajuste final no bloco de treino e avaliacao cega no bloco de teste
res_cls <- list()
pos_w_full <- max(1, sum(y_treino_cls == 0L) / max(1, sum(y_treino_cls == 1L)))

# Logistic Ridge (lambda ajustado via CV temporal expansiva com embargo de 24 h)
f_lr_full <- ajustar_ridge_temporal(X_treino_pad, y_treino_cls, folds, family = "binomial")
message(sprintf("Logistic Ridge - lambda.min (CV temporal 24h): %.4f", f_lr_full$lambda_min))
p_te_lr   <- as.numeric(predict(f_lr_full$modelo, X_teste_pad, s = f_lr_full$lambda_min, type = "response"))

# Random Forest
dt_full <- as.data.frame(X_treino_mat); dt_full$y <- as.factor(y_treino_cls)
f_rf_full <- ranger(y ~ ., data = dt_full, num.trees = 300, probability = TRUE, seed = 42)
p_te_rf   <- predict(f_rf_full, as.data.frame(X_teste_mat))$predictions[, "1"]

# XGBoost
f_xgb_full <- xgb.train(
  params = list(objective = "binary:logistic", eval_metric = "logloss",
                eta = 0.05, max_depth = 3, subsample = 0.8, colsample_bytree = 0.8,
                scale_pos_weight = pos_w_full),
  data = xgb.DMatrix(X_treino_mat, label = y_treino_cls), nrounds = 100, verbose = 0
)
p_te_xgb <- predict(f_xgb_full, xgb.DMatrix(X_teste_mat))

# LightGBM
f_lgb_full <- lgb.train(
  params = list(objective = "binary", metric = "binary_logloss",
                learning_rate = 0.05, num_leaves = 15, min_data_in_leaf = 10,
                scale_pos_weight = pos_w_full, feature_pre_filter = FALSE),
  data = lgb.Dataset(X_treino_mat, label = y_treino_cls), nrounds = 100, verbose = -1
)
p_te_lgb <- predict(f_lgb_full, X_teste_mat)

probs_teste <- list(
  Logistic_Ridge = p_te_lr,
  Random_Forest  = p_te_rf,
  XGBoost        = p_te_xgb,
  LightGBM       = p_te_lgb
)

for (m in modelos_cls) {
  th_cv <- if (length(oof_y[[m]]) > 0 && length(unique(oof_y[[m]])) == 2L) {
    melhor_limiar_f1(oof_y[[m]], oof_p[[m]])
  } else {
    0.50
  }
  res_cls[[length(res_cls) + 1L]] <- metricas_cls(y_teste_cls, probs_teste[[m]], 0.50,  m, "Default")
  res_cls[[length(res_cls) + 1L]] <- metricas_cls(y_teste_cls, probs_teste[[m]], th_cv, m, "CV_Tuned")
}

tab_cls <- bind_rows(res_cls)
print(tab_cls)
write_csv(tab_cls, file.path(dir_saida, "06_junho_homogeneo_classificacao.csv"))

message("\n=== Concluido ===")
message("Resultados salvos em recursos/benchmark/06_junho_homogeneo_*.csv")
