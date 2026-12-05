# ==============================================================================
# Suíte de Figuras
# Pré-requisitos: executar antes 01, 02, 03 e 04 (este script só lê os CSVs gerados)
# Saída: recursos/figuras/fig_0X_*.png
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
  library(patchwork)
})

set.seed(42)

# 1. Caminhos e Validação de Entradas ----
dir_bench   <- "recursos/benchmark"
dir_figuras <- "recursos/figuras"
if (!dir.exists(dir_figuras)) dir.create(dir_figuras, recursive = TRUE, showWarnings = FALSE)

caminho_pred_oos  <- file.path(dir_bench, "predicoes_oos_jun2026.csv")
caminho_lc        <- file.path(dir_bench, "tabela_learning_curve.csv")
caminho_cls       <- file.path(dir_bench, "tabela_benchmark_classificacao.csv")
caminho_custo     <- file.path(dir_bench, "tabela_custo_computacional.csv")
caminho_roi       <- file.path(dir_bench, "tabela_roi_gfs_vs_wrf_mos.csv")

for (arq in c(caminho_pred_oos, caminho_lc, caminho_cls, caminho_custo, caminho_roi)) {
  if (!file.exists(arq)) {
    stop("ERRO: Arquivo obrigatório não encontrado: ", arq,
         " (execute os scripts 01 a 04 antes deste).")
  }
}

message("=== Gerando figuras ===")

# 2. Padrões Visuais ----
# NOTE: "Daltônico-friendly"
cores_algoritmos <- c(
  "Ridge/OLS (baseline)" = "#0072B2",
  "Random Forest"        = "#D55E00",
  "XGBoost"              = "#009E73",
  "LightGBM"             = "#CC79A7"
)
formas_algoritmos <- c(
  "Ridge/OLS (baseline)" = 16,
  "Random Forest"        = 17,
  "XGBoost"              = 15,
  "LightGBM"             = 18
)
cor_observado  <- "grey35"
cor_referencia <- "grey25"

# Normaliza os nomes dos algoritmos
rotular_algoritmo <- function(x) {
  dplyr::recode(
    x,
    "Baseline_Ridge_OLS"      = "Ridge/OLS (baseline)",
    "Baseline_Logistic_Ridge" = "Ridge/OLS (baseline)",
    "Random_Forest"           = "Random Forest",
    "XGBoost"                 = "XGBoost",
    "LightGBM"                = "LightGBM"
  )
}

# Formatação numérica com ponto como milhar e vírgula como decimal
num_br  <- label_number(big.mark = ".", decimal.mark = ",")
num_br1 <- label_number(accuracy = 0.1, big.mark = ".", decimal.mark = ",")
num_br2 <- label_number(accuracy = 0.01, big.mark = ".", decimal.mark = ",")

tema_padrao <- theme_bw(base_size = 10) +
  theme(
    plot.background   = element_rect(fill = "white", colour = NA),
    panel.grid.minor  = element_blank(),
    panel.grid.major  = element_line(colour = "grey90", linewidth = 0.3),
    strip.background  = element_rect(fill = "grey95", colour = "grey70"),
    strip.text        = element_text(face = "bold"),
    legend.position   = "bottom",
    legend.title      = element_blank(),
    plot.title        = element_text(face = "bold", size = 11),
    plot.caption      = element_text(colour = "grey40", size = 7.5, hjust = 0)
  )

# Largura de texto ABNT
salvar_figura <- function(plot, nome, altura_cm) {
  caminho <- file.path(dir_figuras, nome)
  ggsave(caminho, plot, width = 16, height = altura_cm, units = "cm", dpi = 300, bg = "white")
  message("Figura salva: ", caminho)
}

LIMIAR_NEVOEIRO_M <- 3000

# 3. Figura 01 — Série OOS de Visibilidade (Junho/2026) ----
pred_oos <- read_csv(caminho_pred_oos, show_col_types = FALSE) %>%
  mutate(datetime_hora = as.POSIXct(datetime_hora, tz = "UTC"))

# Pequenos múltiplos: cada modelo contra o METAR, evitando sobreposição de 3 linhas horárias
df_fig01 <- pred_oos %>%
  select(datetime_hora, metar_vis_m,
         `Ridge/OLS (baseline)` = pred_ridge_m, LightGBM = pred_lgb_m) %>%
  pivot_longer(c(`Ridge/OLS (baseline)`, LightGBM), names_to = "Modelo", values_to = "pred_m") %>%
  mutate(Modelo = factor(Modelo, levels = c("Ridge/OLS (baseline)", "LightGBM")))

fig01 <- ggplot(df_fig01, aes(x = datetime_hora)) +
  geom_hline(yintercept = LIMIAR_NEVOEIRO_M, linetype = "dashed", colour = cor_referencia, linewidth = 0.4) +
  geom_line(aes(y = metar_vis_m, linetype = "METAR observado"), colour = cor_observado, linewidth = 0.35) +
  geom_line(aes(y = pred_m, colour = Modelo), linewidth = 0.5) +
  facet_wrap(~ Modelo, ncol = 1) +
  scale_colour_manual(values = cores_algoritmos, guide = "none") +
  scale_linetype_manual(values = c("METAR observado" = "solid")) +
  scale_y_continuous(labels = num_br, limits = c(0, 10000), breaks = seq(0, 10000, 2500)) +
  scale_x_datetime(date_breaks = "5 days", date_labels = "%d/%m") +
  annotate("label", x = min(df_fig01$datetime_hora), y = LIMIAR_NEVOEIRO_M, hjust = 0,
           label = "Limiar operacional (3.000 m)", size = 2.4, colour = cor_referencia,
           fill = "white", border.colour = NA, label.padding = unit(0.08, "lines")) +
  labs(
    title = "Visibilidade horária: METAR observado vs. predição OOS (SBGL, jun/2026)",
    x = "Data (UTC)", y = "Visibilidade (m)",
    caption = sprintf("Treino: jan–fev/2026 (739 h). Teste cego: jun/2026 (%d h). Predições limitadas a [0; 10.000] m.",
                      nrow(pred_oos))
  ) +
  tema_padrao
salvar_figura(fig01, "fig_01_oos_regressao_serie_jun2026.png", altura_cm = 11)

# 4. Figura 02 — Curva de Aprendizado OOS ----
df_lc <- read_csv(caminho_lc, show_col_types = FALSE) %>%
  mutate(Algoritmo = factor(rotular_algoritmo(Algoritmo), levels = names(cores_algoritmos))) %>%
  select(Algoritmo, N_horas, `RMSE OOS (m)` = Test_OOS_RMSE, `r de Pearson OOS` = Test_OOS_Pearson) %>%
  pivot_longer(-c(Algoritmo, N_horas), names_to = "Metrica", values_to = "Valor") %>%
  mutate(Metrica = factor(Metrica, levels = c("RMSE OOS (m)", "r de Pearson OOS")))

n_horas_lc <- sort(unique(df_lc$N_horas))

fig02 <- ggplot(df_lc, aes(x = N_horas, y = Valor, colour = Algoritmo, shape = Algoritmo)) +
  geom_vline(xintercept = 144, linetype = "dashed", colour = cor_referencia, linewidth = 0.4) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 2.2) +
  facet_wrap(~ Metrica, scales = "free_y", nrow = 1) +
  scale_colour_manual(values = cores_algoritmos) +
  scale_shape_manual(values = formas_algoritmos) +
  scale_x_continuous(breaks = n_horas_lc, labels = num_br) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title = "Curva de aprendizado: desempenho OOS vs. tamanho da série de treino",
    x = "Horas de treino (prefixo cronológico de jan–fev/2026)", y = NULL,
    caption = "Linha tracejada: 144 h. Teste cego fixo: junho/2026 (715 h)."
  ) +
  tema_padrao
salvar_figura(fig02, "fig_02_learning_curve_oos.png", altura_cm = 8.5)

# 5. Figura 03 — Benchmark de Classificação OOS ----
HSS_PARCIAL_IN_SAMPLE <- 0.516

df_cls <- read_csv(caminho_cls, show_col_types = FALSE) %>%
  mutate(
    Algoritmo = factor(rotular_algoritmo(Algoritmo), levels = names(cores_algoritmos)),
    Regime = recode(Regime_Limiar, "Default_0.50" = "Limiar padrão (0,50)",
                    "CV_Tuned_F1" = "Limiar calibrado na CV (máx. F1)")
  ) %>%
  select(Algoritmo, Regime, HSS = OOS_HSS, `F1-Score` = OOS_F1, `ROC-AUC` = OOS_ROC_AUC) %>%
  pivot_longer(c(HSS, `F1-Score`, `ROC-AUC`), names_to = "Metrica", values_to = "Valor") %>%
  mutate(
    Metrica = factor(Metrica, levels = c("HSS", "F1-Score", "ROC-AUC")),
    Regime = factor(Regime, levels = c("Limiar padrão (0,50)", "Limiar calibrado na CV (máx. F1)"))
  )

# ROC-AUC independe do limiar: mostrar uma única barra por algoritmo
df_cls <- df_cls %>%
  filter(!(Metrica == "ROC-AUC" & Regime == "Limiar calibrado na CV (máx. F1)")) %>%
  mutate(Regime = if_else(Metrica == "ROC-AUC", "Independe do limiar", as.character(Regime)),
         Regime = factor(Regime, levels = c("Limiar padrão (0,50)", "Limiar calibrado na CV (máx. F1)",
                                            "Independe do limiar")))

ref_hss <- data.frame(Metrica = factor("HSS", levels = levels(df_cls$Metrica)), y = HSS_PARCIAL_IN_SAMPLE)

fig03 <- ggplot(df_cls, aes(x = Algoritmo, y = Valor, fill = Regime)) +
  geom_col(position = position_dodge2(width = 0.8, preserve = "single", padding = 0.1), width = 0.75) +
  geom_hline(data = ref_hss, aes(yintercept = y), linetype = "dashed", colour = cor_referencia, linewidth = 0.4) +
  geom_text(data = ref_hss, aes(x = 0.5, y = y, label = "HSS parcial (in-sample) = 0,516"),
            inherit.aes = FALSE, hjust = 0, vjust = -0.4, size = 2.5, colour = cor_referencia) +
  facet_wrap(~ Metrica, nrow = 1) +
  scale_fill_manual(values = c("Limiar padrão (0,50)" = "#0072B2",
                               "Limiar calibrado na CV (máx. F1)" = "#D55E00",
                               "Independe do limiar" = "grey55")) +
  scale_x_discrete(labels = c("Ridge/OLS (baseline)" = "Ridge\n(base)", "Random Forest" = "RF",
                              "XGBoost" = "XGB", "LightGBM" = "LGBM")) +
  scale_y_continuous(labels = num_br2, limits = c(min(0, min(df_cls$Valor)), 1), expand = expansion(mult = c(0, 0.02))) +
  labs(
    title = "Classificação de nevoeiro (vis. ≤ 3.000 m): métricas OOS, junho/2026",
    x = NULL, y = "Valor da métrica",
    caption = paste0("Ridge = regressão logística Ridge; RF = Random Forest; XGB = XGBoost; LGBM = LightGBM.\n",
                     "Treino/CV: jan–fev/2026 (expanding window, 5 folds, embargo 24 h). Teste cego: junho/2026 (715 h).")
  ) +
  tema_padrao +
  guides(fill = guide_legend(nrow = 2))
salvar_figura(fig03, "fig_03_classificacao_oos_benchmark.png", altura_cm = 9.5)

# 6. Figura 04 — Custo Computacional e Armazenamento ----
custo <- read_csv(caminho_custo, show_col_types = FALSE)
pegar <- function(etapa, coluna) custo[[coluna]][custo$Etapa == etapa]

# Agrupamento das etapas (normalizado por hora simulada, pois os horizontes diferem: 24 h vs. 144 h).
rotulo_demais <- "Demais etapas (GFS, WPS, real.exe, CSV)"
rotulo_ml     <- "ML MOS (treino LightGBM)"
seg_diario <- c(
  pegar("07_wrf_exe", "Tempo_s"),
  sum(sapply(c("01_extracao_dados_gfs", "02_conversao_gfs_csv", "03_geogrid",
               "04_ungrib", "05_metgrid", "06_real", "08_wrfout_para_csv"), pegar, coluna = "Tempo_s")),
  pegar("ML_MOS_LightGBM_Treino_OOS", "Tempo_s")
) / 24
seg_mono <- c(pegar("02_wrf_exe_144h", "Tempo_s"), pegar("01_WPS_e_PrePost_144h", "Tempo_s"), 0) / 144
names(seg_diario) <- names(seg_mono) <- c("wrf.exe", rotulo_demais, rotulo_ml)

niveis_etapas <- names(seg_diario)
df_tempo <- bind_rows(
  data.frame(Regime = "Pipeline diário\n(ciclos de 24 h)", Etapa = names(seg_diario), s_por_h = unname(seg_diario)),
  data.frame(Regime = "Execução monolítica\n(144 h)", Etapa = names(seg_mono), s_por_h = unname(seg_mono))
) %>%
  mutate(Etapa = factor(Etapa, levels = rev(niveis_etapas)),
         Regime = factor(Regime, levels = c("Execução monolítica\n(144 h)",
                                            "Pipeline diário\n(ciclos de 24 h)")))

totais_tempo <- df_tempo %>% group_by(Regime) %>% summarise(total = sum(s_por_h), .groups = "drop")
pct_ml <- 100 * pegar("ML_MOS_LightGBM_Treino_OOS", "Tempo_s") / pegar("09_Total_Ciclo_Diario_24h", "Tempo_s")

painel_tempo <- ggplot(df_tempo, aes(x = s_por_h, y = Regime, fill = Etapa)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.4) +
  geom_text(data = totais_tempo, aes(x = total, y = Regime, label = paste0(num_br1(total), " s/h")),
            inherit.aes = FALSE, hjust = -0.1, size = 2.8) +
  scale_fill_manual(values = setNames(c("#0072B2", "#009E73", "#D55E00"), niveis_etapas),
                    breaks = niveis_etapas) +
  scale_x_continuous(labels = num_br, expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "(a) Tempo de parede por hora simulada",
    subtitle = sprintf("ML MOS (treino LightGBM) = %s%% do ciclo diário",
                       format(signif(pct_ml, 2), decimal.mark = ",", scientific = FALSE)),
    x = "Segundos de parede por hora simulada (s/h)", y = NULL
  ) +
  tema_padrao +
  guides(fill = guide_legend(nrow = 2))

# Disco: escala log10 exige marcas de ponto
df_disco <- data.frame(
  Item = c("Monolítico 144 h (sem limpeza)",
           "Diário: pico transitório por ciclo",
           "Diário: CSV d04 persistido (30 dias)",
           "Diário: CSV d04 persistido (1 ciclo)"),
  GB = c(pegar("03_Total_Monolitico_144h", "Disco_GB"),
         sum(sapply(c("01_extracao_dados_gfs", "04_ungrib", "05_metgrid", "06_real", "07_wrf_exe"),
                    pegar, coluna = "Disco_GB")),
         pegar("Serie_Completa_Junho_2026_30_ciclos", "Disco_MB") / 1000,
         pegar("08_wrfout_para_csv", "Disco_MB") / 1000)
) %>%
  mutate(Item = factor(Item, levels = rev(Item)),
         Rotulo = case_when(GB >= 1 ~ paste0(num_br1(GB), " GB"),
                            GB >= 1e-3 ~ paste0(num_br1(GB * 1000), " MB"),
                            TRUE ~ paste0(num_br1(GB * 1e6), " KB")))

painel_disco <- ggplot(df_disco, aes(x = GB, y = Item)) +
  geom_segment(aes(x = 1e-6, xend = GB, yend = Item), colour = "grey70", linewidth = 0.4) +
  geom_point(size = 2.6, colour = "#0072B2") +
  geom_text(aes(label = Rotulo), hjust = -0.25, size = 2.8) +
  scale_x_log10(labels = c("1 KB", "1 MB", "1 GB", "100 GB"), breaks = c(1e-6, 1e-3, 1, 100),
                limits = c(1e-6, 1000)) +
  labs(title = "(b) Ocupação de disco (escala log)", x = "Volume em disco", y = NULL) +
  tema_padrao

fig04 <- (painel_tempo / painel_disco) +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(
    title = "Custo computacional: pipeline diário automatizado vs. execução monolítica",
    caption = paste0("Fonte: etl/configs/etapas.yaml (ciclo diário, 6 núcleos) e Tabela 6 do Relatório Parcial (144 h).\n",
                     "Ambos os regimes: 6 núcleos."),
    theme = tema_padrao
  )
salvar_figura(fig04, "fig_04_roi_tempo_armazenamento.png", altura_cm = 14)

# 7. Figura 05 — Erros de Visibilidade OOS: GFS vs. WRF+MOS ----
roi <- read_csv(caminho_roi, show_col_types = FALSE)

modelos_fig05 <- c(
  "GFS_Raw_Vis_Bruto"     = "GFS\nbruto",
  "GFS_Raw_Vis_Teto_10km" = "GFS\nteto 10 km",
  "WRF_MOS_Ridge"         = "Ridge",
  "WRF_MOS_LightGBM"      = "LGBM"
)

df_fig05 <- roi %>%
  filter(Secao == "Visibilidade_OOS", Modelo %in% names(modelos_fig05)) %>%
  transmute(Modelo = factor(modelos_fig05[Modelo], levels = modelos_fig05),
            Familia = if_else(grepl("^GFS", Modelo), "GFS 0,25° (27 km, 3 h), sem pós-processamento", "WRF d04 (1 km, 1 h) + MOS (ML)"),
            `|Viés|` = abs(Bias), MAE = MAE, RMSE = RMSE, N = N) %>%
  pivot_longer(c(`|Viés|`, MAE, RMSE), names_to = "Metrica", values_to = "Valor_m") %>%
  mutate(Metrica = factor(Metrica, levels = c("|Viés|", "MAE", "RMSE")))

n_fig05 <- unique(df_fig05$N)

fig05 <- ggplot(df_fig05, aes(x = Modelo, y = Valor_m, fill = Familia)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = num_br(round(Valor_m))), vjust = -0.35, size = 2.5) +
  facet_wrap(~ Metrica, nrow = 1) +
  scale_fill_manual(values = c("GFS 0,25° (27 km, 3 h), sem pós-processamento" = "grey55",
                               "WRF d04 (1 km, 1 h) + MOS (ML)" = "#0072B2")) +
  scale_y_continuous(labels = num_br, expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Erro de visibilidade OOS: GFS vs. WRF+MOS (SBGL, junho/2026)",
    x = NULL, y = "Erro (m)",
    caption = sprintf(paste0("N = %d horários de 3 h compartilhados (00–21 UTC). LGBM = LightGBM.\n",
                             "O teto de 10 km iguala o GFS ao alcance máximo reportado pelo METAR."), n_fig05)
  ) +
  tema_padrao +
  theme(axis.text.x = element_text(size = 7)) +
  guides(fill = guide_legend(nrow = 2))
salvar_figura(fig05, "fig_05_roi_pareto_gfs_vs_wrf_mos.png", altura_cm = 10)

message("=== Figuras geradas em: ", dir_figuras, " ===")
