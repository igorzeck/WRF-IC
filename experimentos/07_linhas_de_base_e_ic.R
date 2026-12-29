# ==============================================================================
# Linhas de Base sem Simulação e Intervalo de Confiança do HSS
# Constante de 10 km, persistência (24 h e 1 h) e climatologia horária de junho (2011-2025).
# IC 95% do HSS: bootstrap em blocos diários (10.000 reamostragens)
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

# 1. Configurações de Caminhos e Parâmetros ----
caminho_teste     <- "datasets/processados/test_sbgl_june2026.csv"
caminho_metar     <- "datasets/metar/metar_SBGL_2026_lmlt.csv"
caminho_historico <- "datasets/metar/metar_SBGL_2011_2025_lmlt.csv"
caminho_gfs       <- "datasets/gfs_2026-06-01_2026-06-30.csv"
dir_saida         <- "recursos/benchmark"
caminho_probs     <- file.path(dir_saida, "predicoes_classificacao_oos_jun2026.csv")

limiar_vis_m     <- 3000
teto_vis_m       <- 10000
prop_treino      <- 0.60  # Mesmo corte intrarregime do experimento 06
embargo_horas    <- 24L
n_reamostragens  <- 10000L

entradas <- c(caminho_teste, caminho_metar, caminho_historico, caminho_gfs, caminho_probs)
for (arq in entradas) {
  if (!file.exists(arq)) {
    stop("ERRO: Arquivo obrigatório não encontrado: ", arq)
  }
}

# 2. Funções Auxiliares ----

# Lê um CSV de METAR/SPECI e mantém a pior visibilidade de cada hora UTC.
ler_metar_horario <- function(caminho) {
  read_csv(caminho, show_col_types = FALSE) %>%
    mutate(
      hora_utc = floor_date(as_datetime(datetime, tz = "UTC"), "hour"),
      vis = pmin(as.numeric(vis), teto_vis_m)
    ) %>%
    filter(!is.na(vis)) %>%
    group_by(hora_utc) %>%
    summarise(vis = min(vis), .groups = "drop")
}

calcular_hss <- function(obs, alerta) {
  a <- as.numeric(sum(alerta & obs))
  b <- as.numeric(sum(alerta & !obs))
  c <- as.numeric(sum(!alerta & obs))
  d <- as.numeric(sum(!alerta & !obs))
  denom <- (a + c) * (c + d) + (a + b) * (b + d)
  if (denom > 0) 2 * (a * d - b * c) / denom else 0
}

calcular_roc_auc <- function(obs, prob) {
  postos <- rank(prob)
  n_pos <- sum(obs)
  n_neg <- sum(!obs)
  (sum(postos[obs]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
}

# Métricas contínuas e categóricas de uma previsão de visibilidade (em metros).
avaliar_previsao <- function(obs_m, prev_m, recorte, nome) {
  validos <- !is.na(prev_m)
  obs_m <- obs_m[validos]
  prev_m <- prev_m[validos]

  erro <- prev_m - obs_m
  obs <- obs_m <= limiar_vis_m
  alerta <- prev_m <= limiar_vis_m

  tibble(
    Recorte = recorte,
    Previsao = nome,
    N = length(obs_m),
    RMSE = round(sqrt(mean(erro^2)), 2),
    MAE = round(mean(abs(erro)), 2),
    Vies = round(mean(erro), 2),
    # A previsão constante não tem correlação definida
    Pearson_r = if (sd(prev_m) > 0) round(cor(obs_m, prev_m), 4) else NA_real_,
    TP = sum(alerta & obs),
    FP = sum(alerta & !obs),
    FN = sum(!alerta & obs),
    TN = sum(!alerta & !obs),
    HSS = round(calcular_hss(obs, alerta), 4)
  )
}

# 3. Carga dos Dados ----
message("=== Linhas de base e IC do HSS (Junho/2026) ===")

df_teste <- read_csv(caminho_teste, show_col_types = FALSE) %>%
  mutate(hora_utc = floor_date(as_datetime(datetime_hora, tz = "UTC"), "hour"))

df_metar <- ler_metar_horario(caminho_metar)

df_clima <- ler_metar_horario(caminho_historico) %>%
  filter(month(hora_utc) == 6) %>%
  group_by(hora_dia = hour(hora_utc)) %>%
  summarise(
    vis_clima = mean(vis),
    prob_clima = mean(vis <= limiar_vis_m),
    .groups = "drop"
  )

horas_gfs <- read_csv(caminho_gfs, show_col_types = FALSE) %>%
  pull(datetime) %>%
  as_datetime(tz = "UTC") %>%
  floor_date("hour")

# 4. Construção das Linhas de Base ----
df_base <- df_teste %>%
  transmute(
    hora_utc,
    obs_m = metar_vis_m,
    hora_dia = hour(hora_utc),
    constante_10km = teto_vis_m,
    persistencia_24h = df_metar$vis[match(hora_utc - hours(24), df_metar$hora_utc)],
    persistencia_1h = df_metar$vis[match(hora_utc - hours(1), df_metar$hora_utc)]
  ) %>%
  left_join(df_clima, by = "hora_dia")

# Recortes: série horária completa, horários comuns ao GFS e teste intrarregime
inicio_intra <- floor(nrow(df_base) * prop_treino) + embargo_horas + 1L

recortes <- list(
  horario_completo = rep(TRUE, nrow(df_base)),
  comum_ao_gfs_3h  = df_base$hora_utc %in% horas_gfs,
  intrarregime     = seq_len(nrow(df_base)) >= inicio_intra
)

previsoes <- c(
  constante_10km       = "constante_10km",
  persistencia_24h     = "persistencia_24h",
  persistencia_1h      = "persistencia_1h",
  climatologia_horaria = "vis_clima"
)

tabela_base <- bind_rows(lapply(names(recortes), function(recorte) {
  bloco <- df_base[recortes[[recorte]], ]
  bind_rows(lapply(names(previsoes), function(nome) {
    avaliar_previsao(bloco$obs_m, bloco[[previsoes[[nome]]]], recorte, nome)
  }))
}))

print(tabela_base, n = Inf, width = Inf)
write_csv(tabela_base, file.path(dir_saida, "07_linhas_de_base.csv"))

message(sprintf(
  "Climatologia como probabilidade: ROC-AUC = %.4f | probabilidade máxima = %.4f",
  calcular_roc_auc(df_base$obs_m <= limiar_vis_m, df_base$prob_clima),
  max(df_base$prob_clima)
))

# 5. IC 95% do HSS por Bootstrap em Blocos Diários ----
# NOTE: o bloco diário preserva a autocorrelação entre horas de um mesmo episódio
df_probs <- read_csv(caminho_probs, show_col_types = FALSE)

intervalo_hss <- function(obs, alerta, dias) {
  blocos <- split(seq_along(obs), dias)
  set.seed(42)
  amostras <- replicate(n_reamostragens, {
    i <- unlist(blocos[sample(length(blocos), replace = TRUE)])
    calcular_hss(obs[i], alerta[i])
  })
  quantile(amostras, c(0.025, 0.975), names = FALSE)
}

configuracoes <- df_probs %>%
  distinct(Algoritmo, Limiar_CV) %>%
  mutate(Default_0.50 = 0.50) %>%
  rename(CV_Tuned_F1 = Limiar_CV) %>%
  pivot_longer(
    c(CV_Tuned_F1, Default_0.50),
    names_to = "Regime_Limiar", values_to = "Limiar"
  )

tabela_ic <- bind_rows(lapply(seq_len(nrow(configuracoes)), function(k) {
  cfg <- configuracoes[k, ]
  bloco <- filter(df_probs, Algoritmo == cfg$Algoritmo)
  obs <- bloco$y == 1
  alerta <- bloco$prob >= cfg$Limiar
  ic <- intervalo_hss(obs, alerta, as_date(bloco$datetime_hora))

  cfg %>%
    mutate(
      Alertas = sum(alerta),
      TP = sum(alerta & obs),
      HSS = round(calcular_hss(obs, alerta), 4),
      IC95_inf = round(ic[1], 4),
      IC95_sup = round(ic[2], 4)
    )
}))

print(tabela_ic, n = Inf, width = Inf)
write_csv(tabela_ic, file.path(dir_saida, "07_hss_intervalo_confianca.csv"))

message("\n=== Concluído ===")
message("Resultados salvos em recursos/benchmark/07_*.csv")
