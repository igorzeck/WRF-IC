# ==============================================================================
# Experimento de Curva de Aprendizado e Estabilidade Amostral
# Protocolo anti-vazamento (anti-leakage):
# - Intervalos temporais contíguas e cronologicamente ordenadas (sem amostragem aleatória)
# - Imputação pela mediana e padronização Z-score ajustadas EXCLUSIVAMENTE na intervalo de treino
# - Avaliação sobre o conjunto de teste cego fixo (Junho/2026, 715 horas)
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
dir_saida_csv  <- "recursos/benchmark"

# NOTE: a figura da curva de aprendizado é gerada por experimentos/05_gerar_graficos_artigo.R
if (!dir.exists(dir_saida_csv)) {
  dir.create(dir_saida_csv, recursive = TRUE, showWarnings = FALSE)
}

if (!file.exists(caminho_treino)) {
  stop("ERRO: Dataset de treino não encontrado: ", caminho_treino)
}
if (!file.exists(caminho_teste)) {
  stop("ERRO: Dataset de teste não encontrado: ", caminho_teste)
}

message("=== Iniciando Experimento de Curva de Aprendizado (Fase 1.1) ===")
message("Carregando datasets harmonizados...")

df_treino <- read_csv(caminho_treino, show_col_types = FALSE) %>%
  arrange(datetime_hora)
df_teste  <- read_csv(caminho_teste, show_col_types = FALSE) %>%
  arrange(datetime_hora)

# 2. Definição das 68 Features Preditivas (Idênticas à Fase 1) ----
colunas_meta <- c(
  "datetime_hora", "datetime", "time_local",
  "is_fog_severe", "is_fog_operational", "metar_vis_m"
)
features_candidatas <- setdiff(names(df_treino), colunas_meta)

features_validas <- features_candidatas[sapply(df_treino[features_candidatas], function(col) {
  is.numeric(col) && sum(!is.na(col)) > 0 && var(col, na.rm = TRUE) > 1e-7
})]

p_features <- length(features_validas)
message(sprintf("Total de features selecionadas: %d preditores atmosféricos.", p_features))
message(sprintf("Pool total de treino: %d horas | Teste cego fixo (Junho/2026): %d horas.",
                nrow(df_treino), nrow(df_teste)))

y_teste <- df_teste$metar_vis_m

# 3. Função de Cálculo de Métricas ----
calcular_metricas <- function(y_real, y_pred) {
  # Limite físico operacional da visibilidade horizontal [0, 10.000 m]
  y_pred_trunc <- pmax(0, pmin(10000, y_pred))

  residuos <- y_pred_trunc - y_real
  rmse <- sqrt(mean(residuos^2))
  mae  <- mean(abs(residuos))
  bias <- mean(residuos)

  r <- tryCatch(cor(y_real, y_pred_trunc), error = function(e) NA_real_)

  ss_res <- sum((y_real - y_pred_trunc)^2)
  ss_tot <- sum((y_real - mean(y_real))^2)
  r2 <- if (ss_tot > 0) 1.0 - (ss_res / ss_tot) else 0.0

  list(
    RMSE = round(rmse, 2),
    MAE = round(mae, 2),
    Bias = round(bias, 2),
    R2 = round(r2, 4),
    Pearson = round(r, 4)
  )
}

# 4. Preparação de intervalo Contígua Anti-Leakage ----
preparar_matriz_intervalo <- function(df_tr_slice, df_te, features) {
  X_tr_df <- df_tr_slice[, features, drop = FALSE]
  X_te_df <- df_te[, features, drop = FALSE]

  # Imputação pela mediana calculada exclusivamente na intervalo de treino N
  mediana_slice <- sapply(X_tr_df, median, na.rm = TRUE)
  mediana_slice[is.na(mediana_slice)] <- 0.0

  for (col in features) {
    val_med <- mediana_slice[col]
    X_tr_df[[col]][is.na(X_tr_df[[col]])] <- val_med
    X_te_df[[col]][is.na(X_te_df[[col]])] <- val_med
  }

  X_tr_mat <- as.matrix(X_tr_df)
  X_te_mat <- as.matrix(X_te_df)

  # Padronização Z-score com média e desvio padrão exclusivos da intervalo de treino N
  mu_tr <- colMeans(X_tr_mat)
  sd_tr <- apply(X_tr_mat, 2, sd)
  sd_tr[is.na(sd_tr) | sd_tr == 0] <- 1.0

  X_tr_std <- scale(X_tr_mat, center = mu_tr, scale = sd_tr)
  X_te_std <- scale(X_te_mat, center = mu_tr, scale = sd_tr)

  list(
    X_tr_mat = X_tr_mat,
    X_te_mat = X_te_mat,
    X_tr_std = X_tr_std,
    X_te_std = X_te_std
  )
}

# 5. Loop Experimental sobre Tamanhos Amostrais (N horas) ----
tamanhos_n <- c(48, 96, 144, 300, 500, nrow(df_treino))
modelos <- c("Baseline_Ridge_OLS", "Random_Forest", "XGBoost", "LightGBM")

resultados <- data.frame()

for (n_horas in tamanhos_n) {
  message(sprintf("\n--- Avaliando janela contígua N = %dh ---", n_horas))

  df_slice <- df_treino[1:n_horas, , drop = FALSE]
  y_slice  <- df_slice$metar_vis_m

  mats <- preparar_matriz_intervalo(df_slice, df_teste, features_validas)

  for (m in modelos) {
    gc(verbose = FALSE)
    set.seed(42)
    t_inicio <- Sys.time()

    if (m == "Baseline_Ridge_OLS") {
      fit <- cv.glmnet(mats$X_tr_std, y_slice, alpha = 0)
      t_fim <- Sys.time()

      pred_tr <- as.vector(predict(fit, newx = mats$X_tr_std, s = "lambda.min"))
      pred_te <- as.vector(predict(fit, newx = mats$X_te_std, s = "lambda.min"))

    } else if (m == "Random_Forest") {
      df_rf <- as.data.frame(mats$X_tr_mat)
      df_rf$target <- y_slice
      fit <- ranger(
        formula = target ~ .,
        data = df_rf,
        num.trees = 500,
        mtry = max(1, floor(sqrt(p_features))),
        seed = 42,
        num.threads = max(1, parallel::detectCores() - 1)
      )
      t_fim <- Sys.time()

      pred_tr <- predict(fit, data = as.data.frame(mats$X_tr_mat))$predictions
      pred_te <- predict(fit, data = as.data.frame(mats$X_te_mat))$predictions

    } else if (m == "XGBoost") {
      dtr  <- xgb.DMatrix(data = mats$X_tr_mat, label = y_slice)
      dte  <- xgb.DMatrix(data = mats$X_te_mat, label = y_teste)
      params <- list(
        max_depth = 6,
        eta = 0.05,
        tree_method = "hist",
        objective = "reg:squarederror",
        nthread = max(1, parallel::detectCores() - 1)
      )
      fit <- xgb.train(params = params, data = dtr, nrounds = 100, verbose = 0)
      t_fim <- Sys.time()

      pred_tr <- predict(fit, dtr)
      pred_te <- predict(fit, dte)

    } else if (m == "LightGBM") {
      dtr <- lgb.Dataset(data = mats$X_tr_mat, label = y_slice)
      params <- list(
        objective = "regression",
        metric = "rmse",
        learning_rate = 0.05,
        num_leaves = 31,
        seed = 42,
        verbose = -1,
        num_threads = max(1, parallel::detectCores() - 1)
      )
      fit <- lgb.train(params = params, data = dtr, nrounds = 100, verbose = -1)
      t_fim <- Sys.time()

      pred_tr <- predict(fit, mats$X_tr_mat)
      pred_te <- predict(fit, mats$X_te_mat)
    }

    tempo_s <- round(as.numeric(difftime(t_fim, t_inicio, units = "secs")), 3)
    met_tr  <- calcular_metricas(y_slice, pred_tr)
    met_te  <- calcular_metricas(y_teste, pred_te)

    linha <- data.frame(
      Algoritmo        = m,
      N_horas          = n_horas,
      Train_RMSE       = met_tr$RMSE,
      Train_MAE        = met_tr$MAE,
      Train_R2         = met_tr$R2,
      Test_OOS_RMSE    = met_te$RMSE,
      Test_OOS_MAE     = met_te$MAE,
      Test_OOS_Bias    = met_te$Bias,
      Test_OOS_R2      = met_te$R2,
      Test_OOS_Pearson = met_te$Pearson,
      Tempo_Treino_s   = tempo_s
    )

    resultados <- rbind(resultados, linha)
  }
}

# 6. Cálculo da Redução Marginal de Erro delta RMSE(N) por Algoritmo ----
resultados <- resultados %>%
  arrange(Algoritmo, N_horas) %>%
  group_by(Algoritmo) %>%
  mutate(
    Delta_OOS_RMSE = round(Test_OOS_RMSE - lag(Test_OOS_RMSE), 2)
  ) %>%
  ungroup() %>%
  arrange(N_horas, match(Algoritmo, modelos))

# 7. Análise ----
caminho_csv <- file.path(dir_saida_csv, "tabela_learning_curve.csv")
write_csv(resultados, caminho_csv)
message(sprintf("\nTabela de curva de aprendizado salva em: %s", caminho_csv))
print(as.data.frame(resultados))
