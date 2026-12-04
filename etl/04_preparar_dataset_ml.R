# ==============================================================================
# Harmonização e alinhamento temporal entre saídas do WRF e dados METAR
# ==============================================================================

suppressPackageStartupMessages({
  library(optparse)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(janitor)
})

# 1. Definição de Argumentos da Linha de Comando ----
option_list <- list(
  make_option(
    c("-w", "--wrf"),
    type = "character",
    default = "datasets/wrfout_d04_2026-06-01_2026-06-30.csv",
    help = "Caminho do arquivo CSV de saída do WRF [padrão: %default]",
    metavar = "CAMINHO"
  ),
  make_option(
    c("-m", "--metar"),
    type = "character",
    default = "datasets/metar/metar_SBGL_2026_lmlt.csv",
    help = "Caminho do arquivo CSV de observações METAR [padrão: %default]",
    metavar = "CAMINHO"
  ),
  make_option(
    c("-o", "--output"),
    type = "character",
    default = "datasets/processados/.unified_wrfout_metar_dataset.csv",
    help = "Caminho do arquivo CSV de saída processado [padrão: %default]",
    metavar = "CAMINHO"
  )
)

opt_parser <- OptionParser(
  option_list = option_list,
  description = "Harmonização de dados WRF-METAR com engenharia de atributos sem leaks"
)
opt <- parse_args(opt_parser)

# Validação da existência dos arquivos de entrada
if (!file.exists(opt$wrf)) {
  stop(sprintf("ERRO: Arquivo WRF não encontrado: %s", opt$wrf))
}
if (!file.exists(opt$metar)) {
  stop(sprintf("ERRO: Arquivo METAR não encontrado: %s", opt$metar))
}

message("=== Iniciando Pipeline de Harmonização WRF-METAR ===")
message(sprintf("WRF Input:   %s", opt$wrf))
message(sprintf("METAR Input: %s", opt$metar))
message(sprintf("Output:      %s", opt$output))

# Função robusta de parse temporal para UTC truncado na hora inteira
parse_to_utc_hour <- function(x) {
  if (inherits(x, "POSIXt")) {
    dt <- as_datetime(x, tz = "UTC")
  } else {
    dt <- parse_date_time(x, orders = c("ymd HMS", "ymd HM", "ymd", "ymd_hms", "ymd_hm"), tz = "UTC", quiet = TRUE)
  }
  floor_date(dt, unit = "hour")
}

# 2. Leitura e Limpeza dos Dados do WRF ----
message("1. Carregando e limpando dados brutos do WRF...")
df_wrf_raw <- read_csv(opt$wrf, show_col_types = FALSE) %>%
  clean_names()

# Se datetime estiver ausente, abortar
if (!"datetime" %in% names(df_wrf_raw)) {
  stop("ERRO: Coluna 'datetime' não encontrada no arquivo WRF.")
}

# Tratamento temporal determinístico (UTC e truncamento para hora inteira)
df_wrf <- df_wrf_raw %>%
  mutate(
    datetime_hora = parse_to_utc_hour(datetime)
  ) %>%
  filter(!is.na(datetime_hora)) %>%
  # Tira duplicatas de bordas de execução (ex: 00:00:00 repetido entre ciclos diários)
  arrange(datetime_hora) %>%
  distinct(datetime_hora, .keep_all = TRUE)

message(sprintf("   WRF processado: %d linhas horárias únicas.", nrow(df_wrf)))

# Padronização de nomes e unidades físicas no WRF
# Se wind_speed e wind_angle existirem, mapear para 10m
if ("wind_speed" %in% names(df_wrf) && !"wind_speed_10m" %in% names(df_wrf)) {
  df_wrf <- df_wrf %>% mutate(wind_speed_10m = wind_speed)
}
if ("wind_angle" %in% names(df_wrf) && !"wind_direction_10m" %in% names(df_wrf)) {
  df_wrf <- df_wrf %>% mutate(wind_direction_10m = wind_angle)
}

# Normalização de unidades de pressão (Pa -> hPa caso necessário)
if ("pressure" %in% names(df_wrf)) {
  media_p <- mean(df_wrf$pressure, na.rm = TRUE)
  if (!is.na(media_p) && media_p > 2000) {
    message("   Detectada pressão em Pascals (Pa). Convertendo para hPa...")
    df_wrf <- df_wrf %>% mutate(pressure = pressure / 100)
  }
}

if ("mean_sea_level_pressure_eta_model" %in% names(df_wrf)) {
  media_slp <- mean(df_wrf$mean_sea_level_pressure_eta_model[df_wrf$mean_sea_level_pressure_eta_model > 100], na.rm = TRUE)
  if (!is.na(media_slp) && media_slp > 2000) {
    message("   Detectada MSLP em Pascals (Pa). Convertendo para hPa...")
    df_wrf <- df_wrf %>% mutate(mean_sea_level_pressure_eta_model = mean_sea_level_pressure_eta_model / 100)
  }
  # Imputar zeros em MSLP com pressão de superfície se houver falha no cálculo do WRF
  df_wrf <- df_wrf %>%
    mutate(
      mean_sea_level_pressure_eta_model = if_else(
        mean_sea_level_pressure_eta_model <= 500 | is.na(mean_sea_level_pressure_eta_model),
        pressure,
        mean_sea_level_pressure_eta_model
      )
    )
}

# 3. Derivações Físicas ----
message("2. Calculando índices termodinâmicos e microfísicos...")
# Temperature (HTGL) em Kelvin e "Dew point" (HTGL) estava em Celsius
# Converte-se Temperature -> Celsius antes da diferença para calcular DPD
df_wrf <- df_wrf %>%
  mutate(
    # Conversões para Celsius
    temp_htgl_c = temperature_htgl - 273.15,
    temp_sfc_c = temperature_sfc - 273.15,
    
    # 1. Depressão do Ponto de Orvalho (DPD) em °C
    dpd = temp_htgl_c - dew_point_temperature_htgl,
    
    # 2. Gradiente Térmico Superfície - 2m (Delta T) em K
    delta_t = temperature_sfc - temperature_htgl,
    
    # 3. Déficit de Saturação (0 = saturado, 1 = ar totalmente seco)
    sat_def = 1.0 - (relative_humidity_htgl / 100.0),
    
    # 4. Cisalhamento Vertical de Baixos Níveis (Wind Shear Index)
    wind_shear = sqrt(
      (u_component_of_wind_spdy - u_component_of_wind_htgl)^2 +
      (v_component_of_wind_spdy - v_component_of_wind_htgl)^2
    ),
    
    # Ciclo Diurno Solar (sin/cos de 24h)
    hour_utc = hour(datetime_hora),
    sin_hour = sin(2 * pi * hour_utc / 24),
    cos_hour = cos(2 * pi * hour_utc / 24)
  )

# 4. Leitura e Limpeza dos Dados METAR ----
message("3. Carregando e harmonizando dados METAR observados...")
df_metar_raw <- read_csv(opt$metar, show_col_types = FALSE) %>%
  clean_names()

if (!"datetime" %in% names(df_metar_raw)) {
  stop("ERRO: Coluna 'datetime' não encontrada no arquivo METAR.")
}

# Identificar a coluna de visibilidade observada
# NOTE: Isso existe devido a datasets com colunas com nomes diferentes, idealmente deveria ser padronizado!
col_vis <- NULL
if ("vis" %in% names(df_metar_raw)) {
  col_vis <- "vis"
} else if ("visibility" %in% names(df_metar_raw)) {
  col_vis <- "visibility"
} else if ("metar_vis_m" %in% names(df_metar_raw)) {
  col_vis <- "metar_vis_m"
} else if ("metar_vis_km" %in% names(df_metar_raw)) {
  df_metar_raw <- df_metar_raw %>% mutate(vis = metar_vis_km * 1000)
  col_vis <- "vis"
} else {
  stop("ERRO: Coluna de visibilidade não localizada no arquivo METAR.")
}

df_metar <- df_metar_raw %>%
  mutate(
    datetime_hora = parse_to_utc_hour(datetime),
    metar_vis_m = pmin(as.numeric(.data[[col_vis]]), 10000)
  ) %>%
  filter(!is.na(datetime_hora), !is.na(metar_vis_m)) %>%
  # Se houver múltiplos METARs na mesma hora (SPECI), manter a visibilidade mínima (pior condição)
  group_by(datetime_hora) %>%
  summarise(
    metar_vis_m = min(metar_vis_m, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    is_fog_severe = as.integer(metar_vis_m < 1000),
    is_fog_operational = as.integer(metar_vis_m <= 3000)
  )

message(sprintf("   METAR processado: %d observações horárias válidas.", nrow(df_metar)))

# 5. Inner Join pelo datetime ----
message("4. Realizando alinhamento temporal e Inner Join...")
df_alinhado <- df_wrf %>%
  inner_join(df_metar, by = "datetime_hora") %>%
  mutate(
    time_local = with_tz(datetime_hora, tzone = "America/Sao_Paulo")
  ) %>%
  arrange(datetime_hora)

message(sprintf("   Dataset pareado resultante: %d instantes sincronizados.", nrow(df_alinhado)))

# 6. Engenharia de Lags sem Vazamento Temporal ----
message("5. Gerando defasagens temporais estritas (Lags t-1, t-3, t-6) nas variáveis atmosféricas...")
# Variáveis atmosféricas selecionadas para criação de lags preditivos
vars_lags <- c(
  "mean_sea_level_pressure_eta_model",
  "temperature_htgl",
  "dew_point_temperature_htgl",
  "relative_humidity_htgl",
  "relative_humidity_hybl",
  "wind_speed_10m",
  "total_cloud_cover",
  "precipitable_water",
  "dpd",
  "delta_t",
  "sat_def",
  "wind_shear"
)

# Intersect com as colunas efetivamente presentes
vars_lags_presentes <- intersect(vars_lags, names(df_alinhado))

df_lagged <- df_alinhado
for (v in vars_lags_presentes) {
  df_lagged[[paste0(v, "_lag1")]] <- lag(df_lagged[[v]], 1)
  df_lagged[[paste0(v, "_lag3")]] <- lag(df_lagged[[v]], 3)
  df_lagged[[paste0(v, "_lag6")]] <- lag(df_lagged[[v]], 6)
}

# Remoção das primeiras 6 horas de aquecimento/warmup para garantir matriz 100% preenchida
# NOTE: 6 hooras pois é o tamanho do maior periodo de lag selecionado
df_final <- df_lagged %>%
  filter(!is.na(.data[[paste0(vars_lags_presentes[1], "_lag6")]]))

# 7. Persistência do Dataset Processado ----
out_dir <- dirname(opt$output)
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
}

write_csv(df_final, opt$output)
message(sprintf("=== Concluído com sucesso! Salvo em: %s (%d linhas, %d colunas) ===", 
                opt$output, nrow(df_final), ncol(df_final)))
