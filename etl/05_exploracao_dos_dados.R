# ==============================================================================
# Exploração de Dados METAR (SBGL) — Ocorrência de Nevoeiro por Mês e Estação
# coloridas por estação do ano (Verão, Outono, Inverno, Primavera).
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(ggplot2)
})

# 1. Parâmetros e Caminhos ----
caminho_metar       <- "datasets/metar/metar_SBGL_2011_2026.csv"
caminho_saida       <- "recursos/figuras/fig_06_exploracao_nevoeiro_estacao.png"
caminho_csv_saida   <- "recursos/incidencia_nevoeiro_mes.csv"
caminho_csv_estacao <- "recursos/incidencia_nevoeiro_estacao.csv"

# 2011-2025 para considerar apenas anos completos na agregação sazonal
ano_min <- 2011
ano_max <- 2025
limiar_vis_m <- 1000

if (!file.exists(caminho_metar)) {
  stop("ERRO: Arquivo METAR não encontrado: ", caminho_metar)
}

dir_saida <- dirname(caminho_saida)
if (!dir.exists(dir_saida)) {
  dir.create(dir_saida, recursive = TRUE, showWarnings = FALSE)
}

# 2. Leitura e Filtragem dos Dados ----
message("=== Carregando dados METAR históricos (SBGL) ===")
df_metar <- read_csv(caminho_metar, show_col_types = FALSE) %>%
  mutate(
    datetime = as_datetime(datetime, tz = "UTC"),
    ano = year(datetime),
    mes = month(datetime),
    vis = as.numeric(vis)
  ) %>%
  filter(ano >= ano_min, ano <= ano_max)

# 3. Agregação por Mês e Estação do Ano ----
meses_pt <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun",
              "Jul", "Ago", "Set", "Out", "Nov", "Dez")
estacoes_ordem <- c("Verão", "Outono", "Inverno", "Primavera")

tabela_mensal <- tibble(
  mes = 1:12,
  mes_nome = factor(meses_pt, levels = meses_pt),
  estacao = factor(
    case_when(
      mes %in% c(12, 1, 2)  ~ "Verão",
      mes %in% c(3, 4, 5)   ~ "Outono",
      mes %in% c(6, 7, 8)   ~ "Inverno",
      mes %in% c(9, 10, 11) ~ "Primavera"
    ),
    levels = estacoes_ordem
  )
)

df_agregado <- df_metar %>%
  filter(!is.na(vis), vis < limiar_vis_m) %>%
  count(mes, name = "horas_nevoeiro") %>%
  right_join(tabela_mensal, by = "mes") %>%
  mutate(horas_nevoeiro = replace_na(horas_nevoeiro, 0L)) %>%
  arrange(mes)

n_anos <- n_distinct(df_metar$ano)
df_csv_mensal <- df_agregado %>%
  transmute(
    mes_nome = as.character(mes_nome),
    estacao = as.character(estacao),
    horas_nevoeiro_acumuladas = horas_nevoeiro,
    media_horas_por_ano = round(horas_nevoeiro / n_anos, 2)
  )

write_csv(df_csv_mensal, caminho_csv_saida)
message(sprintf("Tabela mensal atualizada em: %s (%d anos)", caminho_csv_saida, n_anos))

df_totais_estacao <- df_metar %>%
  left_join(tabela_mensal %>% select(mes, estacao), by = "mes") %>%
  count(estacao, name = "total_registros")

df_nevoeiro_estacao <- df_agregado %>%
  group_by(estacao) %>%
  summarise(horas_nevoeiro_acumuladas = sum(horas_nevoeiro), .groups = "drop")

total_casos_nevoeiro <- sum(df_nevoeiro_estacao$horas_nevoeiro_acumuladas)

df_csv_estacao <- df_nevoeiro_estacao %>%
  left_join(df_totais_estacao, by = "estacao") %>%
  transmute(
    estacao = as.character(estacao),
    horas_nevoeiro_acumuladas,
    media_horas_por_ano = round(horas_nevoeiro_acumuladas / n_anos, 2),
    total_registros,
    percentual_registros = round((horas_nevoeiro_acumuladas / total_registros) * 100, 3),
    percentual_casos = round((horas_nevoeiro_acumuladas / total_casos_nevoeiro) * 100, 2)
  )

write_csv(df_csv_estacao, caminho_csv_estacao)
message(sprintf("Tabela por estação atualizada em: %s (%d anos)", caminho_csv_estacao, n_anos))

print(df_agregado %>% select(mes_nome, estacao, horas_nevoeiro))

# 4. Geração do Gráfico ----
cores_estacoes <- c(
  "Verão"     = "#E69F00",
  "Outono"    = "#56B4E9",
  "Inverno"   = "#0072B2",
  "Primavera" = "#CC79A7"
)

grafico <- ggplot(df_agregado, aes(x = mes_nome, y = horas_nevoeiro, fill = estacao)) +
  geom_col(width = 0.78) +
  scale_fill_manual(values = cores_estacoes, name = "Estação") +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(
    breaks = seq(0, 80, by = 20),
    minor_breaks = seq(0, 80, by = 10),
    expand = expansion(mult = c(0.02, 0.08))
  ) +
  labs(
    x = "Mês",
    y = sprintf("Observações METAR/SPECI com nevoeiro (< %dm)", limiar_vis_m)
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.4),
    panel.grid.minor.y = element_line(color = "grey95", linewidth = 0.3),
    axis.title = element_text(size = 11, color = "grey15"),
    axis.text = element_text(size = 10, color = "grey25")
  )

ggsave(
  filename = caminho_saida,
  plot = grafico,
  width = 9,
  height = 5.2,
  dpi = 300,
  bg = "white"
)

# TODO: Renomear fig_x para terem nomes em ordem
message(sprintf("Gráfico salvo com sucesso em: %s", caminho_saida))
