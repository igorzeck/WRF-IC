# ==============================================================================
# Benchmark de algoritmos de Machine Learning (LightGBM, Random Forest, XGBoost e Ridge/OLS Baseline)
# sob validação temporal estrita (Expanding Window CV com embargo de 24h e teste cego OOS - Out-of-specifications).
# Embargo: ausência de dados do final de uma cour ao início de outra
#          para garantir não haver correlação "serial"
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
# O caminho do prcessado  é obtido com o parâmetro --wrf em datasets\parcial\wrfout_d04_jan-fev.csv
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

message("=== Iniciando Benchmark Rigoroso de Algoritmos (Fase 1) ===")
message("Carregando datasets harmonizados...")

df_treino <- read_csv(caminho_treino, show_col_types = FALSE)
df_teste  <- read_csv(caminho_teste, show_col_types = FALSE)

# 2. Definição da Matriz de Features e Variável Alvo ----
colunas_meta <- c("datetime_hora", "datetime", "time_local", "is_fog_severe", "is_fog_operational", "metar_vis_m")
features_candidatas <- setdiff(names(df_treino), colunas_meta)

# Seleção estrita de preditores válidos com variância > 0
features_validas <- features_candidatas[sapply(df_treino[features_candidatas], function(col) {
  is.numeric(col) && sum(!is.na(col)) > 0 && var(col, na.rm = TRUE) > 1e-7
})]

message(sprintf("Total de features selecionadas: %d preditores atmosféricos.", length(features_validas)))

X_treino_df <- df_treino[, features_validas]
y_treino    <- df_treino$metar_vis_m

X_teste_df  <- df_teste[, features_validas]
y_teste     <- df_teste$metar_vis_m

# Imputação estrita baseada exclusivamente na mediana do conjunto de treino (anti-leakage)
mediana_treino <- sapply(X_treino_df, median, na.rm = TRUE)
for (col in features_validas) {
  val_med <- mediana_treino[col]
  X_treino_df[[col]][is.na(X_treino_df[[col]])] <- val_med
  X_teste_df[[col]][is.na(X_teste_df[[col]])]   <- val_med
}

X_treino_mat <- as.matrix(X_treino_df)
X_teste_mat  <- as.matrix(X_teste_df)

# Padronização do Z-score com parâmetros obtidos EXCLUSIVAMENTE do treino
media_treino <- colMeans(X_treino_mat)
desvio_treino <- apply(X_treino_mat, 2, sd)
desvio_treino[desvio_treino == 0] <- 1.0

X_treino_padronizado <- scale(X_treino_mat, center = media_treino, scale = desvio_treino)
X_teste_padronizado  <- scale(X_teste_mat, center = media_treino, scale = desvio_treino)

# 3. Funções de Cálculo de Métricas de Avaliação ----
calcular_metricas <- function(y_real, y_pred, rotulo = "Modelo") {
  # Garantir limitação física operacional (visibilidade entre 0 e 10.000m)
  y_pred_trunc <- pmax(0, pmin(10000, y_pred))
  
  n <- length(y_real)
  residuos <- y_pred_trunc - y_real
  rmse <- sqrt(mean(residuos^2))
  mae  <- mean(abs(residuos))
  bias <- mean(residuos)
  
  r <- tryCatch(cor(y_real, y_pred_trunc), error = function(e) NA_real_)
  
  ss_res <- sum((y_real - y_pred_trunc)^2)
  ss_tot <- sum((y_real - mean(y_real))^2)
  r2 <- if (ss_tot > 0) 1.0 - (ss_res / ss_tot) else 0.0
  
  data.frame(
    Modelo = rotulo,
    RMSE = round(rmse, 2),
    MAE = round(mae, 2),
    Bias = round(bias, 2),
    R2_SkillScore = round(r2, 4),
    Pearson_r = round(r, 4)
  )
}

# 4. Configuração da Validação Cruzada Temporal Expansiva (5-Fold com Embargo de 24h) ----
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
  }
}

message(sprintf("Validação Cruzada criada: %d folds temporais com embargo de 24h.", length(folds)))

# 5. Treinamento e Avaliação em Validação Cruzada (CV) ----
modelos <- c("Baseline_Ridge_OLS", "Random_Forest", "XGBoost", "LightGBM")
metricas_cv <- list()

for (m in modelos) {
  cv_rmse_list <- c()
  cv_mae_list  <- c()
  cv_bias_list <- c()
  cv_r2_list   <- c()
  cv_r_list    <- c()
  
  for (f in seq_along(folds)) {
    tr_idx  <- folds[[f]]$train
    val_idx <- folds[[f]]$val
    
    X_f_tr  <- X_treino_mat[tr_idx, , drop = FALSE]
    y_f_tr  <- y_treino[tr_idx]
    X_f_val <- X_treino_mat[val_idx, , drop = FALSE]
    y_f_val <- y_treino[val_idx]
    
    # Padronização interna no fold
    mu_f <- colMeans(X_f_tr)
    sd_f <- apply(X_f_tr, 2, sd)
    sd_f[sd_f == 0] <- 1.0
    X_f_tr_std  <- scale(X_f_tr, center = mu_f, scale = sd_f)
    X_f_val_std <- scale(X_f_val, center = mu_f, scale = sd_f)
    
    if (m == "Baseline_Ridge_OLS") {
      fit <- cv.glmnet(X_f_tr_std, y_f_tr, alpha = 0)
      pred_val <- as.vector(predict(fit, newx = X_f_val_std, s = "lambda.min"))
    } else if (m == "Random_Forest") {
      df_f_tr <- as.data.frame(X_f_tr)
      df_f_tr$target <- y_f_tr
      fit <- ranger(
        formula = target ~ .,
        data = df_f_tr,
        num.trees = 500,
        mtry = max(1, floor(sqrt(ncol(X_f_tr)))),
        seed = 42,
        num.threads = parallel::detectCores() - 1
      )
      pred_val <- predict(fit, data = as.data.frame(X_f_val))$predictions
    } else if (m == "XGBoost") {
      dtr <- xgb.DMatrix(data = X_f_tr, label = y_f_tr)
      dval <- xgb.DMatrix(data = X_f_val, label = y_f_val)
      params <- list(
        max_depth = 6,
        eta = 0.05,
        tree_method = "hist",
        objective = "reg:squarederror",
        nthread = parallel::detectCores() - 1
      )
      fit <- xgb.train(params = params, data = dtr, nrounds = 100, verbose = 0)
      pred_val <- predict(fit, dval)
    } else if (m == "LightGBM") {
      dtr <- lgb.Dataset(data = X_f_tr, label = y_f_tr)
      params <- list(
        objective = "regression",
        metric = "rmse",
        learning_rate = 0.05,
        num_leaves = 31,
        seed = 42,
        verbose = -1,
        num_threads = parallel::detectCores() - 1
      )
      fit <- lgb.train(params = params, data = dtr, nrounds = 100, verbose = -1)
      pred_val <- predict(fit, X_f_val)
    }
    
    met_fold <- calcular_metricas(y_f_val, pred_val, m)
    cv_rmse_list <- c(cv_rmse_list, met_fold$RMSE)
    cv_mae_list  <- c(cv_mae_list, met_fold$MAE)
    cv_bias_list <- c(cv_bias_list, met_fold$Bias)
    cv_r2_list   <- c(cv_r2_list, met_fold$R2_SkillScore)
    cv_r_list    <- c(cv_r_list, met_fold$Pearson_r)
  }
  
  metricas_cv[[m]] <- list(
    RMSE = mean(cv_rmse_list),
    MAE  = mean(cv_mae_list),
    Bias = mean(cv_bias_list),
    R2   = mean(cv_r2_list),
    Pearson = mean(cv_r_list)
  )
}

# 6. Treinamento Completo e Avaliação no Teste Cego OOS ----
message("Treinando modelos completos e avaliando no conjunto de teste OOS (Junho/2026)...")

tabela_final <- data.frame()
p_features <- ncol(X_treino_mat)

for (m in modelos) {
  gc(verbose = FALSE)
  t_inicio <- Sys.time()
  
  if (m == "Baseline_Ridge_OLS") {
    fit_full <- cv.glmnet(X_treino_padronizado, y_treino, alpha = 0)
    t_fim <- Sys.time()
    
    # Latência de inferência
    t_inf_ini <- Sys.time()
    pred_treino <- as.vector(predict(fit_full, newx = X_treino_padronizado, s = "lambda.min"))
    pred_teste  <- as.vector(predict(fit_full, newx = X_teste_padronizado, s = "lambda.min"))
    t_inf_fim <- Sys.time()
    
  } else if (m == "Random_Forest") {
    df_rf_tr <- as.data.frame(X_treino_mat)
    df_rf_tr$target <- y_treino
    fit_full <- ranger(
      formula = target ~ .,
      data = df_rf_tr,
      num.trees = 500,
      mtry = max(1, floor(sqrt(p_features))),
      seed = 42,
      num.threads = parallel::detectCores() - 1
    )
    t_fim <- Sys.time()
    
    t_inf_ini <- Sys.time()
    pred_treino <- predict(fit_full, data = as.data.frame(X_treino_mat))$predictions
    pred_teste  <- predict(fit_full, data = as.data.frame(X_teste_mat))$predictions
    t_inf_fim <- Sys.time()
    
  } else if (m == "XGBoost") {
    dtr_full <- xgb.DMatrix(data = X_treino_mat, label = y_treino)
    dtest    <- xgb.DMatrix(data = X_teste_mat, label = y_teste)
    params <- list(
      max_depth = 6,
      eta = 0.05,
      tree_method = "hist",
      objective = "reg:squarederror",
      nthread = parallel::detectCores() - 1
    )
    fit_full <- xgb.train(params = params, data = dtr_full, nrounds = 100, verbose = 0)
    t_fim <- Sys.time()
    
    t_inf_ini <- Sys.time()
    pred_treino <- predict(fit_full, dtr_full)
    pred_teste  <- predict(fit_full, dtest)
    t_inf_fim <- Sys.time()
    
  } else if (m == "LightGBM") {
    dtr_full <- lgb.Dataset(data = X_treino_mat, label = y_treino)
    params <- list(
      objective = "regression",
      metric = "rmse",
      learning_rate = 0.05,
      num_leaves = 31,
      seed = 42,
      verbose = -1,
      num_threads = parallel::detectCores() - 1
    )
    fit_full <- lgb.train(params = params, data = dtr_full, nrounds = 100, verbose = -1)
    t_fim <- Sys.time()
    
    t_inf_ini <- Sys.time()
    pred_treino <- predict(fit_full, X_treino_mat)
    pred_teste  <- predict(fit_full, X_teste_mat)
    t_inf_fim <- Sys.time()
  }
  
  duracao_treino_seg <- as.numeric(difftime(t_fim, t_inicio, units = "secs"))
  latencia_total_ms  <- as.numeric(difftime(t_inf_fim, t_inf_ini, units = "secs")) * 1000
  latencia_100_ms    <- (latencia_total_ms / (nrow(X_treino_mat) + nrow(X_teste_mat))) * 100
  
  met_tr   <- calcular_metricas(y_treino, pred_treino, m)
  met_test <- calcular_metricas(y_teste, pred_teste, m)
  
  linha <- data.frame(
    Algoritmo = m,
    Train_RMSE = met_tr$RMSE,
    Train_MAE = met_tr$MAE,
    Train_R2 = met_tr$R2_SkillScore,
    CV_RMSE = round(metricas_cv[[m]]$RMSE, 2),
    CV_MAE = round(metricas_cv[[m]]$MAE, 2),
    CV_R2 = round(metricas_cv[[m]]$R2, 4),
    Test_OOS_RMSE = met_test$RMSE,
    Test_OOS_MAE = met_test$MAE,
    Test_OOS_Bias = met_test$Bias,
    Test_OOS_R2 = met_test$R2_SkillScore,
    Test_OOS_Pearson = met_test$Pearson_r,
    Tempo_Treino_s = round(duracao_treino_seg, 3),
    Latencia_100_pts_ms = round(latencia_100_ms, 2)
  )
  
  tabela_final <- rbind(tabela_final, linha)
}

# 7. Verificação dos Critérios de Aceite e Portões de Qualidade ----
message("\n=== Validação dos Portões de Qualidade (Quality Gates) ===")
for (i in 1:nrow(tabela_final)) {
  mod_nome <- tabela_final$Algoritmo[i]
  r2_test  <- tabela_final$Test_OOS_R2[i]
  
  if (r2_test > 0.95) {
    warning(sprintf("ALERTA DE VAZAMENTO: %s obteve R² = %.4f (> 0.95), indicando potencial data leakage!", 
                    mod_nome, r2_test))
  } else if (r2_test >= 0.50 && r2_test <= 0.88) {
    message(sprintf("[PASS] %s: R² de teste = %.4f dentro da faixa física honesta (0.50 - 0.88).", 
                    mod_nome, r2_test))
  } else {
    message(sprintf("[INFO] %s: R² de teste = %.4f.", mod_nome, r2_test))
  }
}

# 8. Relatório ----
caminho_csv_benchmark <- file.path(dir_saida, "tabela_benchmark_algoritmos.csv")
write_csv(tabela_final, caminho_csv_benchmark)
message(sprintf("\nTabela de benchmark salva com sucesso em: %s", caminho_csv_benchmark))
print(tabela_final)
