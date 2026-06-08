# 07b_estimation_jk.R
# ──────────────────────────────────────────────────────────────────────────────
# Robustez Jarociński-Karadi. Reemplaza 07 (inmutable en main). Resuelve:
#   1. Y: portfolio_equity_usd_q (trimestral), no annual-repeated.
#   2. Muestra EME: filter(country_group == "EME").
#   3. Signos JK SIN doble negación.
#   4. Input: panel_master_proxies.csv (del RAP), no panel_master_proxies_jk.csv.
#
# CONVENCIÓN VERIFICADA: JK crudo negativo = expansivo (MP_pm 2020-03-03 = -0.169).
# Igual que r_t = -r_t_hf. Los jk_* NO se niegan.

library(tidyverse)
library(fixest)
library(here)

panel_jk <- read_csv(here("data/processed/panel_master_proxies.csv"),
                       show_col_types = FALSE) |>
    filter(country_group == "EME") |>
    mutate(
      r_t = -r_t_hf,
      # JK fuente: negativo=expansivo (verificado: 2020Q1 MP_pm=-0.191).
      # r_t = -r_t_hf: positivo=expansivo. Para que ambas series sean comparables
      # (positivo=expansivo en todas), negamos los jk_*:
      jk_MP_pm   = -jk_MP_pm,
      jk_CBI_pm  = -jk_CBI_pm,
      jk_MP_med  = -jk_MP_med,
      jk_CBI_med = -jk_CBI_med,
      jk_pc1     = -jk_pc1,
      # Interacciones (después de corregir signos)
      inter_speed_rt   = r_t * A_speed_lag1,
      inter_herding_rt = r_t * A_herding_lag1,
      across(starts_with("jk_"),
             list(inter_speed   = ~ . * A_speed_lag1,
                  inter_herding = ~ . * A_herding_lag1),
             .names = "{.fn}_{.col}")
      )

# ── Cargar y unir cluster assignments ─────────────────────────────────────────
clusters <- read_csv(here("data/interim/cluster_assignments.csv"),
                     show_col_types = FALSE) |>
  select(iso3c, cluster_k4)

panel_jk <- panel_jk |>
  left_join(clusters, by = "iso3c") |>
  mutate(cluster_f = as.factor(cluster_k4))


# ── Verificar convención de signo JK ─────────────────────────────────────────
cat("Chequeo signo JK 2020Q1 (recorte COVID; esperado POSITIVO):\n")
panel_jk |>
  distinct(year, quarter, jk_MP_pm, jk_CBI_pm) |>
  filter(year == 2020, quarter == 1) |>
  print()


# ── Modelos ───────────────────────────────────────────────────────────────────

# Benchmark: r_t_hf corregido (tu modelo principal)
m_benchmark <- feols(
  I(portfolio_equity_usd_q / 1e9) ~ r_t + A_speed_lag1 + inter_speed_rt | iso3c,
  data    = filter(panel_jk, !is.na(r_t)),
  cluster = ~iso3c
)

# Función auxiliar JK
estimar_jk <- function(shock_var, inter_var, data) {
  feols(
    as.formula(paste0(
      "I(portfolio_equity_usd_q/1e9) ~ ", shock_var,
      " + A_speed_lag1 + ", inter_var, " | iso3c"
    )),
    data    = filter(data, !is.na(.data[[shock_var]])),
    cluster = ~iso3c
  )
}


m_MP_pm  <- estimar_jk("jk_MP_pm",  "inter_speed_jk_MP_pm",  panel_jk)
m_CBI_pm <- estimar_jk("jk_CBI_pm", "inter_speed_jk_CBI_pm", panel_jk)
m_MP_med <- estimar_jk("jk_MP_med", "inter_speed_jk_MP_med", panel_jk)
m_CBI_med<- estimar_jk("jk_CBI_med","inter_speed_jk_CBI_med",panel_jk)

# ── Tabla comparativa unificada ───────────────────────────────────────────────
# Opción 1: exportar a LaTeX y convertir (más profesional)
etable(
  m_benchmark, m_MP_pm, m_CBI_pm, m_MP_med, m_CBI_med,
  headers = c("r_t_hf\n(USMPD)", "JK MP\n(sign restr.)",
              "JK CBI\n(sign restr.)", "JK MP\n(mediana)", "JK CBI\n(mediana)"),
  dict = c(
    r_t                    = "Shock MP",
    jk_MP_pm               = "Shock MP",
    jk_CBI_pm              = "Shock MP",
    jk_MP_med              = "Shock MP",
    jk_CBI_med             = "Shock MP",
    A_speed_lag1           = "A_speed (t-1)",
    inter_speed_rt         = "Shock × A_speed (t-1)",
    inter_speed_jk_MP_pm   = "Shock × A_speed (t-1)",
    inter_speed_jk_CBI_pm  = "Shock × A_speed (t-1)",
    inter_speed_jk_MP_med  = "Shock × A_speed (t-1)",
    inter_speed_jk_CBI_med = "Shock × A_speed (t-1)"
  ),
  fitstat = c("n", "r2"),
  file    = here("reports", "figures", "tabla_jk_shocks.tex"),
  tex     = TRUE
)

# Opción 2: con modelsummary (más control visual, PNG directo)
library(modelsummary)
library(gt)

modelsummary(
  list(
    "r_t_hf (USMPD)"      = m_benchmark,
    "JK MP (sign restr.)" = m_MP_pm,
    "JK CBI (sign restr.)"= m_CBI_pm,
    "JK MP (mediana)"     = m_MP_med,
    "JK CBI (mediana)"    = m_CBI_med
  ),
  coef_map = c(
    "r_t"                    = "Shock MP",
    "jk_MP_pm"               = "Shock MP",
    "jk_CBI_pm"              = "Shock MP",
    "jk_MP_med"              = "Shock MP",
    "jk_CBI_med"             = "Shock MP",
    "A_speed_lag1"           = "A_speed (t-1)",
    "inter_speed_rt"         = "Shock × A_speed (t-1)",
    "inter_speed_jk_MP_pm"   = "Shock × A_speed (t-1)",
    "inter_speed_jk_CBI_pm"  = "Shock × A_speed (t-1)",
    "inter_speed_jk_MP_med"  = "Shock × A_speed (t-1)",
    "inter_speed_jk_CBI_med" = "Shock × A_speed (t-1)"
  ),
  stars   = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map = c("nobs", "r.squared"),
  output  = "gt"
) |>
  tab_header(
    title    = "Robustez: series alternativas de shock monetario",
    subtitle = "Variable dependiente: flujos de portafolio de equity (USD bn)"
  ) |>
  tab_source_note("SE clusterizados a nivel país. FE de país en todos los modelos.
                   Positivo = expansivo en todas las series.") |>
  gtsave(here("reports", "figures", "07b_tabla_jk_shocks.png"))

message("Guardada: reports/figures/tabla_jk_shocks.png")


# Cluster como factor — solo para visualizaciones descriptivas (scatter)
# Los modelos m_cluster_int y m_cluster_full están DESACTIVADOS:
# el cluster fue construido sobre 30 países (incluye AEs), los centroides
# están influenciados por AEs → r_t:cluster_f no es interpretable en EME-only.
# El cluster es solo descriptivo; ver scatter abajo.
panel_jk <- panel_jk |>
  mutate(cluster_f = as.factor(cluster_k4))

#m_cluster_int <- feols(
#  I(portfolio_equity_usd_q / 1e9) ~ r_t * cluster_f + A_speed_lag1 | iso3c,
#  data    = panel_jk,
#  cluster = ~iso3c
#)
#m_cluster_full <- feols(
#  I(portfolio_equity_usd_q / 1e9) ~ r_t + A_speed_lag1 + inter_speed_rt +
#    r_t:cluster_f | iso3c,
#  data    = panel_jk,
#  cluster = ~iso3c
#)
#etable(m_benchmark, m_cluster_int, m_cluster_full,
#       headers = c("Benchmark", "Shock × Cluster", "Ambos"),
#       fitstat = c("n", "r2"), tex = FALSE)


p_shocks_temporales <- panel_jk |>
  mutate(date = as.Date(paste(year, (quarter - 1) * 3 + 1, "01", sep = "-"))) |>
  distinct(date, r_t_hf, jk_MP_pm, jk_CBI_pm, jk_MP_med, jk_CBI_med, jk_pc1) |>
  pivot_longer(cols = -date, names_to = "variable", values_to = "valor") |>
  ggplot(aes(x = date, y = valor, color = variable)) +
  geom_line(size = 0.8) +
  facet_wrap(~variable, scales = "free_y") +
  theme_minimal() +
  labs(
    title    = "Evolución Temporal de Shocks y Retornos",
    subtitle = "Signos corregidos: Positivo = Expansivo",
    x = "Fecha", y = "Valor", color = "Variable"
  ) +
  theme(legend.position = "bottom")

ggsave(
  filename = here("reports", "figures", "07b_fig_shocks_temporales.png"),
  plot     = p_shocks_temporales,
  width    = 12, height = 7, dpi = 150
)

message("Guardado: reports/figures/shocks_temporales.png")

# Scatter: efecto del shock por cluster
# Eje X: A_speed_lag1 (proxy algorítmica)
# Eje Y: portfolio_equity_usd_q (flujos trimestrales)
# Color: cluster

cluster_colors <- c("1" = "#2166ac", "2" = "#d6604d", 
                    "3" = "#4dac26", "4" = "#9b59b6")

cluster_labels <- c(
  "1" = "Cluster 1\n(CHL, MYS, TUR, ZAF)",
  "2" = "Cluster 2\n(ARG, CHN, COL...)",
  "3" = "Cluster 3\n(BRA, IND)",
  "4" = "Cluster 4\n(KEN, MEX, NGA, PER)"
)

p_scatter_v2 <- panel_jk |>
  filter(!is.na(A_speed_lag1), !is.na(portfolio_equity_usd_q), 
         !is.na(cluster_f), !is.na(r_t)) |>
  mutate(
    Y = portfolio_equity_usd_q / 1e9,
    # Winsorizar al percentil 2-98 por cluster para sacar outliers extremos
    Y_wins = case_when(
      Y > quantile(Y, 0.98, na.rm = TRUE) ~ quantile(Y, 0.98, na.rm = TRUE),
      Y < quantile(Y, 0.02, na.rm = TRUE) ~ quantile(Y, 0.02, na.rm = TRUE),
      TRUE ~ Y
    ),
    A_wins = case_when(
      A_speed_lag1 > quantile(A_speed_lag1, 0.98, na.rm = TRUE) ~ 
        quantile(A_speed_lag1, 0.98, na.rm = TRUE),
      TRUE ~ A_speed_lag1
    )
  ) |>
  ggplot(aes(x = A_wins, y = Y_wins, color = cluster_f)) +
  geom_point(alpha = 0.4, size = 1.8) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = cluster_colors, labels = cluster_labels) +
  facet_wrap(~cluster_f, scales = "free_y",
             labeller = labeller(cluster_f = cluster_labels)) +
  labs(
    title    = "Flujos de portafolio vs. velocidad algorítmica por cluster",
    subtitle = "Winsorizado P2–P98. Línea punteada = cero (salida neta de capital).",
    x        = "A_speed (t-1)",
    y        = "Portfolio equity (USD bn)",
    color    = NULL,
    caption  = "Fuente: BIS CBS, elaboración propia. Clusters k-means (k=4)."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    strip.text      = element_text(face = "bold", size = 10),
    plot.title      = element_text(face = "bold")
  )

ggsave(here("reports", "figures", "07b_fig_scatter_aspeed.png"),
       p_scatter_v2, width = 10, height = 7, dpi = 150)