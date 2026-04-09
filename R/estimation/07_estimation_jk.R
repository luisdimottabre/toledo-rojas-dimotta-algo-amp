# 07_estimation_jk.R
library(tidyverse)
library(fixest)
library(here)

panel_jk <- read_csv(here("data/processed/panel_master_proxies_jk.csv"),
                     show_col_types = FALSE) |>
  mutate(
    # Corrección de signo r_t_hf: positivo = contractivo en la fuente
    r_t = -r_t_hf,
    
    # Corrección de signo JK: misma convención que r_t_hf original
    # positivo en fuente = expansivo → negamos para positivo = contractivo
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

# ── Verificar convención de signo JK ─────────────────────────────────────────
cat("Chequeo signo JK en 2020Q1 (Fed recortó 150bps — debería ser negativo si positivo=contractivo):\n")
panel_jk |>
  distinct(year, quarter, jk_MP_pm, jk_CBI_pm) |>
  filter(year == 2020, quarter == 1) |>
  print()

# ── Modelos ───────────────────────────────────────────────────────────────────

# Benchmark: r_t_hf corregido (tu modelo principal)
m_benchmark <- feols(
  I(portfolio_equity_usd / 1e9) ~ r_t + A_speed_lag1 + inter_speed_rt | iso3c,
  data    = filter(panel_jk, !is.na(r_t)),
  cluster = ~iso3c
)

# Función auxiliar JK
estimar_jk <- function(shock_var, inter_var, data) {
  feols(
    as.formula(paste0(
      "I(portfolio_equity_usd/1e9) ~ ", shock_var,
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
etable(
  m_benchmark, m_MP_pm, m_CBI_pm, m_MP_med, m_CBI_med,
  headers = c(
    "r_t_hf\n(USMPD)",
    "JK MP\n(sign restr.)",
    "JK CBI\n(sign restr.)",
    "JK MP\n(mediana)",
    "JK CBI\n(mediana)"
  ),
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
  tex     = FALSE
)

p_shocks_temporales <- panel_jk |>
  select(year, r_t_hf, jk_MP_pm, jk_CBI_pm, jk_MP_med, jk_CBI_med, jk_pc1) |>
  mutate(
    r_t        = -r_t_hf,
    jk_MP_pm   = -jk_MP_pm,
    jk_CBI_pm  = -jk_CBI_pm,
    jk_MP_med  = -jk_MP_med,
    jk_CBI_med = -jk_CBI_med,
    jk_pc1     = -jk_pc1
  ) |>
  select(-r_t_hf) |>
  pivot_longer(cols = -year, names_to = "variable", values_to = "valor") |>
  ggplot(aes(x = year, y = valor, color = variable)) +
  geom_line(size = 0.8) +
  facet_wrap(~variable, scales = "free_y") +
  theme_minimal() +
  labs(
    title    = "Evolución Temporal de Shocks y Retornos",
    subtitle = "Signos corregidos: Positivo = Contractivo",
    x = "Año", y = "Valor", color = "Variable"
  ) +
  theme(legend.position = "bottom")

ggsave(
  filename = here("reports", "figures", "shocks_temporales.png"),
  plot     = p_shocks_temporales,
  width    = 12, height = 7, dpi = 150
)

message("Guardado: reports/figures/shocks_temporales.png")