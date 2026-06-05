# =============================================================================
# 08_triple_interaction.R
# Modelo de triple interacción: régimen de crisis × shock monetario × proxy
#
# Extensión de 05_panel_estimation.R — NO modifica modelos existentes.
#
# Modelo:
#   Y_{it} = β₁·r_t + β₂·Crisis_t + β₃·(r_t × Crisis_t)
#          + β₄·(A_{i,t-1} × Crisis_t) + β₅·(r_t × A_{i,t-1})
#          + γ·(r_t × A_{i,t-1} × Crisis_t) + μ_i + ε_{it}
#
# Hipótesis central: γ < 0
#   En períodos de crisis, mayor presencia algorítmica amplifica el efecto
#   contractivo de los shocks de la Fed sobre flujos de portafolio EME.
#
# La triple interacción endogeniza la heterogeneidad de régimen dentro de un
# solo modelo, en lugar de estimarla por submuestra (como en sección 6 de 05).
#
# Input:  data/processed/panel_master_proxies.csv
# Output: reports/figures/tabla_triple_interaction.png
#         reports/figures/mfx_triple_speed.png
#         reports/figures/mfx_triple_herding.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")


# ── 1. Cargar y preparar ──────────────────────────────────────────────────────

panel <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                  show_col_types = FALSE) %>%
  filter(country_group == "EME") %>%
  mutate(
    # Variable dependiente en USD bn para coeficientes legibles
    Y = portfolio_equity_usd_q / 1e9,
    
    # Shock monetario: negado para convención estándar (positivo = expansivo)
    # Verificado empíricamente: 2020Q1 = -0.474 → emergencia Fed → expansivo
    r_t = -r_t_hf,
    
    # Dummy de régimen: GFC 2008-09 y COVID 2020-21
    # Consistente con la definición usada en 05_panel_estimation.R sección 6
    crisis_d = as.integer(year %in% c(2008, 2009, 2020, 2021)),
    
    # ── Interacciones dobles ──────────────────────────────────────────────────
    
    # Shock × régimen
    r_crisis          = r_t * crisis_d,
    
    # Proxy × régimen (captura nivel diferencial de presencia algorítmica
    # en crisis vs. períodos normales, independiente del shock)
    A_speed_crisis    = A_speed_lag1   * crisis_d,
    A_herding_crisis  = A_herding_lag1 * crisis_d,
    
    # Shock × proxy (efecto de amplificación en períodos normales — β₅)
    inter_speed       = r_t * A_speed_lag1,
    inter_herding     = r_t * A_herding_lag1,
    
    # ── Triple interacción ────────────────────────────────────────────────────
    # Este es el coeficiente γ: amplificación *adicional* en crisis
    # Se construye explícitamente (no con * en la fórmula) para mayor control
    # sobre qué entra en la tabla y los tests
    tri_speed         = r_t * A_speed_lag1   * crisis_d,
    tri_herding       = r_t * A_herding_lag1 * crisis_d
    
  ) %>%
  filter(!is.na(Y), !is.na(r_t))

message("Obs disponibles: ", nrow(panel))
message("  Crisis  (2008-09, 2020-21): ", sum(panel$crisis_d == 1))
message("  Normales:                   ", sum(panel$crisis_d == 0))
message("  A_speed_lag1 no-NA:  ", sum(!is.na(panel$A_speed_lag1)))
message("  A_herding_lag1 no-NA:", sum(!is.na(panel$A_herding_lag1)))


# ── 2. Modelos de triple interacción ──────────────────────────────────────────
#
# Estructura de coeficientes en MT1/MT2:
#
#   ∂Y/∂r_t | Normal (crisis_d=0) = β₁ + β₅ · A
#   ∂Y/∂r_t | Crisis (crisis_d=1) = (β₁ + β₃) + (β₅ + γ) · A
#
# γ < 0 indica que en crisis la pendiente del efecto marginal respecto a A
# es más negativa → a mayor presencia algorítmica, mayor amplificación del shock.


# MT1 — Triple interacción: A_speed
mt1 <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed | iso3c,
  data    = panel,
  cluster = ~iso3c
)

# MT2 — Triple interacción: A_herding
mt2 <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel,
  cluster = ~iso3c
)

# MT3 — Ambas proxies simultáneamente (modelo saturado)
# Permite evaluar si la amplificación opera por velocidad, herding, o ambas
mt3 <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1   + A_speed_crisis   + inter_speed   + tri_speed +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel,
  cluster = ~iso3c
)

# MT4 — Con pull factors: test de estabilidad de γ
# Si γ_MT4 ≈ γ_MT1 → el problema de endogeneidad de pull factors es
# empíricamente menor y no requiere IV; el canal algorítmico es robusto.
# VIX entra como control continuo de condiciones financieras globales.
mt4 <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
    gdp_growth + ca_gdp + vix | iso3c,
  data    = panel,
  cluster = ~iso3c
)

message("\nModelos MT1–MT4 estimados.")


# ── 3. Tabla de resultados ────────────────────────────────────────────────────

coef_labels <- c(
  "r_t"              = "Shock MP  (β₁)",
  "crisis_d"         = "Crisis  (β₂)",
  "r_crisis"         = "r_t × Crisis  (β₃)",
  "A_speed_lag1"     = "A_speed (t-1)  (b)",
  "A_speed_crisis"   = "A_speed (t-1) × Crisis  (β₄)",
  "inter_speed"      = "r_t × A_speed (t-1)  (β₅)",
  "tri_speed"        = "r_t × A_speed (t-1) × Crisis  [γ]",
  "A_herding_lag1"   = "A_herding (t-1)  (b)",
  "A_herding_crisis" = "A_herding (t-1) × Crisis  (β₄)",
  "inter_herding"    = "r_t × A_herding (t-1)  (β₅)",
  "tri_herding"      = "r_t × A_herding (t-1) × Crisis  [γ]",
  "gdp_growth"       = "Crecimiento PBI",
  "ca_gdp"           = "Cuenta corriente / PBI",
  "vix"              = "VIX"
)

tabla_triple <- modelsummary(
  list(
    "MT1 — Speed"         = mt1,
    "MT2 — Herding"       = mt2,
    "MT3 — Ambas"         = mt3,
    "MT4 — Pull factors"  = mt4
  ),
  coef_rename = coef_labels,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "Triple interacción: régimen × shock de política monetaria × proxy algorítmica",
    subtitle = "Variable dependiente: Flujos de portafolio de equity (USD bn)"
  ) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país absorbidos en todos los modelos.
     Crisis = {2008, 2009, 2020, 2021}. Convención r_t: positivo = expansivo.
     γ (triple interacción) es el test de la hipótesis central: amplificación
     algorítmica condicional al régimen de estrés financiero.
     MT4 incluye pull factors para test de estabilidad de γ."
  )

gtsave(tabla_triple,
       here("reports", "figures", "tabla_triple_interaction.png"))

message("Tabla guardada: reports/figures/tabla_triple_interaction.png")


# ── 4. Efectos marginales de la triple interacción ────────────────────────────
#
# La función de efecto marginal ∂Y/∂r_t depende de A y del régimen:
#   Normal  (crisis_d = 0):  β₁        + β₅ · A
#   Crisis  (crisis_d = 1):  (β₁ + β₃) + (β₅ + γ) · A
#
# Usamos delta method para propagar la incertidumbre de los cuatro
# coeficientes relevantes (β₁, β₃, β₅, γ).

# ── Función auxiliar: efecto marginal + SE (delta method) ─────────────────────
calc_mfx_triple <- function(A_val, crisis_val, coefs_vec, vcov_mat) {
  # coefs_vec debe tener nombres "r_t", "r_crisis", "inter_speed"/"inter_herding",
  # "tri_speed"/"tri_herding" — se pasa el subset relevante
  b1 <- coefs_vec[1]; b3 <- coefs_vec[2]
  b5 <- coefs_vec[3]; g  <- coefs_vec[4]
  
  mfx <- b1 + b3 * crisis_val + b5 * A_val + g * A_val * crisis_val
  
  # Gradiente del efecto marginal respecto a (β₁, β₃, β₅, γ):
  J <- matrix(c(1, crisis_val, A_val, A_val * crisis_val), nrow = 1)
  var_mfx <- as.numeric(J %*% vcov_mat %*% t(J))
  se_mfx  <- sqrt(max(var_mfx, 0))
  
  tibble(
    A       = A_val,
    mfx     = mfx,
    se_mfx  = se_mfx,
    ci_low  = mfx - 1.645 * se_mfx,
    ci_high = mfx + 1.645 * se_mfx,
    regime  = if (crisis_val == 1) "Crisis" else "Normal"
  )
}

# ── Helper: armar curvas completas para una proxy dada ────────────────────────
build_mfx_curves <- function(model, proxy_col,
                             coef_names = c("r_t", "r_crisis",
                                            "inter_name", "tri_name")) {
  cfs    <- coef(model)[coef_names]
  vc     <- vcov(model)[coef_names, coef_names]
  A_grid <- seq(
    quantile(panel[[proxy_col]], 0.05, na.rm = TRUE),
    quantile(panel[[proxy_col]], 0.95, na.rm = TRUE),
    length.out = 100
  )
  bind_rows(
    map_dfr(A_grid, calc_mfx_triple,
            crisis_val = 0, coefs_vec = cfs, vcov_mat = vc),
    map_dfr(A_grid, calc_mfx_triple,
            crisis_val = 1, coefs_vec = cfs, vcov_mat = vc)
  ) %>%
    mutate(regime = factor(regime, levels = c("Normal", "Crisis")))
}

# ── Curvas para A_speed (MT1) ──────────────────────────────────────────────────
mfx_speed <- build_mfx_curves(
  mt1, "A_speed_lag1",
  coef_names = c("r_t", "r_crisis", "inter_speed", "tri_speed")
)

p_mfx_speed <- ggplot(mfx_speed,
                      aes(x = A, y = mfx, color = regime, fill = regime)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              alpha = 0.12, color = NA) +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = c("Normal" = "#2166ac", "Crisis" = "#d6604d")) +
  scale_fill_manual(values  = c("Normal" = "#2166ac", "Crisis" = "#d6604d")) +
  labs(
    title    = "Efecto marginal del shock monetario sobre flujos de portafolio",
    subtitle = "∂Y/∂r_t = (β₁ + β₃·C) + (β₅ + γ·C) × A_speed  |  IC 90%  |  FE país",
    x        = "A_speed_{i,t-1}  (percentiles 5–95)",
    y        = "Efecto marginal (USD bn)",
    color    = "Régimen", fill = "Régimen",
    caption  = "Delta method sobre SE clusterizados a nivel país."
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold"),
        legend.position = "bottom")

ggsave(file.path(FIGURES_DIR, "mfx_triple_speed.png"),
       p_mfx_speed, width = 9, height = 5.5, dpi = 150)
message("Gráfico guardado: reports/figures/mfx_triple_speed.png")

# ── Curvas para A_herding (MT2) ───────────────────────────────────────────────
mfx_herding <- build_mfx_curves(
  mt2, "A_herding_lag1",
  coef_names = c("r_t", "r_crisis", "inter_herding", "tri_herding")
)

p_mfx_herding <- ggplot(mfx_herding,
                        aes(x = A, y = mfx, color = regime, fill = regime)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              alpha = 0.12, color = NA) +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = c("Normal" = "#2166ac", "Crisis" = "#d6604d")) +
  scale_fill_manual(values  = c("Normal" = "#2166ac", "Crisis" = "#d6604d")) +
  labs(
    title    = "Efecto marginal del shock monetario sobre flujos de portafolio",
    subtitle = "∂Y/∂r_t = (β₁ + β₃·C) + (β₅ + γ·C) × A_herding  |  IC 90%  |  FE país",
    x        = "A_herding_{i,t-1}  (percentiles 5–95)",
    y        = "Efecto marginal (USD bn)",
    color    = "Régimen", fill = "Régimen",
    caption  = "Delta method sobre SE clusterizados a nivel país."
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold"),
        legend.position = "bottom")

ggsave(file.path(FIGURES_DIR, "mfx_triple_herding.png"),
       p_mfx_herding, width = 9, height = 5.5, dpi = 150)
message("Gráfico guardado: reports/figures/mfx_triple_herding.png")


# ── 5. Tabla de efectos marginales en percentiles ─────────────────────────────
# Evaluamos ∂Y/∂r_t en P10, P25, P50, P75, P90 de A_speed
# para cada régimen — esta es la tabla que va al paper.

pct_labels <- c("P10", "P25", "P50", "P75", "P90")
pct_vals   <- quantile(panel$A_speed_lag1,
                       c(0.10, 0.25, 0.50, 0.75, 0.90), na.rm = TRUE)

cfs_mt1 <- coef(mt1)[c("r_t", "r_crisis", "inter_speed", "tri_speed")]
vc_mt1  <- vcov(mt1)[c("r_t", "r_crisis", "inter_speed", "tri_speed"),
                     c("r_t", "r_crisis", "inter_speed", "tri_speed")]

mfx_pct <- map2_dfr(pct_vals, pct_labels, function(a_val, lbl) {
  bind_rows(
    calc_mfx_triple(a_val, 0, cfs_mt1, vc_mt1),
    calc_mfx_triple(a_val, 1, cfs_mt1, vc_mt1)
  ) %>%
    mutate(percentil = lbl)
}) %>%
  select(regime, percentil, A, mfx, se_mfx, ci_low, ci_high) %>%
  mutate(across(c(A, mfx, se_mfx, ci_low, ci_high), ~ round(.x, 3)))

message("\n=== EFECTOS MARGINALES ∂Y/∂r_t EN PERCENTILES — A_speed (MT1) ===")
print(mfx_pct, n = 10)


# ── 6. Test de estabilidad de γ ───────────────────────────────────────────────
# Comparación MT1 (sin pull factors) vs MT4 (con pull factors):
#   γ estable → endogeneidad de pull factors es empíricamente menor
#   γ inestable → pull factors median el efecto (canal distinto al algorítmico)

g_mt1 <- coef(mt1)["tri_speed"]
g_mt4 <- coef(mt4)["tri_speed"]

message("\n=== TEST DE ESTABILIDAD DE γ (tri_speed) ===")
message(sprintf("  MT1 — sin controles macro:  γ = %+.4f", g_mt1))
message(sprintf("  MT4 — con pull factors:     γ = %+.4f", g_mt4))
message(sprintf("  Diferencia relativa:         %.1f%%",
                abs(g_mt4 - g_mt1) / abs(g_mt1) * 100))
message("  Interpretación: si |Δrelativa| < 20%% → canal algorítmico es robusto.")


message("\n08_triple_interaction.R completado.")