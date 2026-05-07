# =============================================================================
# 10_dynamic_panel.R
# Corrección de especificación: agrega Y_{t-1} como control en los modelos
# principales para corregir el sesgo por omisión de persistencia en Y.
#
# Motivación (T4a en A_testing_frequencies.R):
#   Autocorrelación media de Y = 0.803 → los flujos son muy persistentes.
#   Omitir Y_{t-1} sesga todos los coeficientes, incluyendo γ.
#   Con T ≈ 100 trimestres y N = 20, el Nickell bias es ≈ 1/T → despreciable.
#   Se usa FE estándar con Y_{t-1} explícito.
#
# Lógica: NO modificamos 05 ni 06. Reestimamos los modelos clave agregando
#   Y_{t-1} y comparamos γ con y sin el control.
#   Si γ es estable → el sesgo de persistencia no explicaba la falta de significatividad.
#   Si γ cambia → la especificación original estaba sesgada.
#
# Modelos reestimados:
#   D1 — M2 (speed) + Y_{t-1}
#   D2 — M3 (herding) + Y_{t-1}
#   D3 — M4 (ambas proxies) + Y_{t-1}
#   D4 — MT1 (triple interacción speed) + Y_{t-1}
#   D5 — MT4 (triple interacción + pull factors) + Y_{t-1}
#
# Input:  data/processed/panel_master_proxies.csv
# Output: reports/figures/tabla_dynamic.png
#         reports/figures/tabla_gamma_stability.png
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
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(
    Y     = portfolio_equity_usd / 1e9,
    Y_lag = lag(Y, 1)          # Y_{t-1}: una obs perdida por país al inicio
  ) %>%
  ungroup() %>%
  mutate(
    r_t      = -r_t_hf,
    crisis_d = as.integer(year %in% c(2008, 2009, 2020, 2021)),
    
    # Interacciones dobles
    inter_speed   = r_t * A_speed_lag1,
    inter_herding = r_t * A_herding_lag1,
    
    # Interacciones para triple
    r_crisis         = r_t * crisis_d,
    A_speed_crisis   = A_speed_lag1   * crisis_d,
    A_herding_crisis = A_herding_lag1 * crisis_d,
    tri_speed        = r_t * A_speed_lag1   * crisis_d,
    tri_herding      = r_t * A_herding_lag1 * crisis_d
  ) %>%
  filter(!is.na(Y), !is.na(r_t), !is.na(Y_lag))  # pierde ~20 obs (1 por país)

message("Obs con Y_lag disponible: ", nrow(panel))
message("  (pérdida esperada: ~20 obs, una por país)")


# ── 2. Modelos sin Y_{t-1} (benchmark desde 05 y 06) ─────────────────────────
# Los reestimamos aquí sobre la muestra restringida (con Y_lag no-NA)
# para que la comparación sea sobre el MISMO conjunto de observaciones.

b2 <- feols(Y ~ r_t + A_speed_lag1   + inter_speed             | iso3c,
            data = panel, cluster = ~iso3c)

b3 <- feols(Y ~ r_t + A_herding_lag1 + inter_herding           | iso3c,
            data = panel, cluster = ~iso3c)

b4 <- feols(Y ~ r_t + A_speed_lag1   + A_herding_lag1 +
              inter_speed + inter_herding                       | iso3c,
            data = panel, cluster = ~iso3c)

bt1 <- feols(Y ~ r_t + crisis_d + r_crisis +
               A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed | iso3c,
             data = panel, cluster = ~iso3c)

bt4 <- feols(Y ~ r_t + crisis_d + r_crisis +
               A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
               gdp_growth + ca_gdp + vix                       | iso3c,
             data = panel, cluster = ~iso3c)


# ── 3. Modelos CON Y_{t-1} ────────────────────────────────────────────────────

d1 <- feols(Y ~ Y_lag + r_t + A_speed_lag1   + inter_speed     | iso3c,
            data = panel, cluster = ~iso3c)

d2 <- feols(Y ~ Y_lag + r_t + A_herding_lag1 + inter_herding   | iso3c,
            data = panel, cluster = ~iso3c)

d3 <- feols(Y ~ Y_lag + r_t + A_speed_lag1   + A_herding_lag1 +
              inter_speed + inter_herding                       | iso3c,
            data = panel, cluster = ~iso3c)

d4 <- feols(Y ~ Y_lag + r_t + crisis_d + r_crisis +
              A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed | iso3c,
            data = panel, cluster = ~iso3c)

d5 <- feols(Y ~ Y_lag + r_t + crisis_d + r_crisis +
              A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
              gdp_growth + ca_gdp + vix                        | iso3c,
            data = panel, cluster = ~iso3c)

message("Modelos D1–D5 estimados.")


# ── 4. Tabla completa de modelos dinámicos ────────────────────────────────────

coef_labels <- c(
  "Y_lag"            = "Y_{t-1}",
  "r_t"              = "Shock MP (β₁)",
  "crisis_d"         = "Crisis (β₂)",
  "r_crisis"         = "r_t × Crisis (β₃)",
  "A_speed_lag1"     = "A_speed (t-1)",
  "A_speed_crisis"   = "A_speed (t-1) × Crisis (β₄)",
  "inter_speed"      = "r_t × A_speed (t-1) (β₅)",
  "tri_speed"        = "r_t × A_speed (t-1) × Crisis [γ]",
  "A_herding_lag1"   = "A_herding (t-1)",
  "inter_herding"    = "r_t × A_herding (t-1)",
  "gdp_growth"       = "Crecimiento PBI",
  "ca_gdp"           = "Cuenta corriente / PBI",
  "vix"              = "VIX"
)

tabla_dynamic <- modelsummary(
  list(
    "D1 — Speed"        = d1,
    "D2 — Herding"      = d2,
    "D3 — Ambas"        = d3,
    "D4 — Triple"       = d4,
    "D5 — Triple+pulls" = d5
  ),
  coef_rename = coef_labels,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "Especificación dinámica: modelos con Y_{t-1} como control",
    subtitle = "Variable dependiente: Flujos de portafolio de equity (USD bn)"
  ) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país absorbidos.
     Y_{t-1} corrige sesgo por persistencia (autocorrelación = 0.803).
     Nickell bias ≈ 1/T ≈ 1% con T ≈ 100 — despreciable.
     Crisis = {2008, 2009, 2020, 2021}. Convención r_t: positivo = expansivo."
  )

gtsave(tabla_dynamic,
       here("reports", "figures", "tabla_dynamic.png"))
message("Guardada: tabla_dynamic.png")


# ── 5. Tabla de estabilidad de γ ──────────────────────────────────────────────
# Comparación directa: γ sin Y_{t-1} (benchmark) vs. γ con Y_{t-1} (dinámico)
# Esta es la tabla que va a Toledo y Rojas.

extract_coef <- function(model, coef_name, model_label) {
  cfs <- coef(model)
  ses <- sqrt(diag(vcov(model)))
  pvs <- 2 * pnorm(-abs(cfs / ses))
  
  if (!coef_name %in% names(cfs)) {
    return(tibble(modelo = model_label, coef = coef_name,
                  estimado = NA_real_, se = NA_real_, pval = NA_real_))
  }
  
  tibble(
    modelo   = model_label,
    coef     = coef_name,
    estimado = round(cfs[coef_name], 3),
    se       = round(ses[coef_name], 3),
    pval     = round(pvs[coef_name], 3)
  )
}

# Extraer γ (tri_speed) e inter_speed de todos los modelos relevantes
estabilidad <- bind_rows(
  # γ en triple interacción
  extract_coef(bt1, "tri_speed",   "MT1 sin Y_lag (benchmark)"),
  extract_coef(d4,  "tri_speed",   "D4  con Y_lag"),
  extract_coef(bt4, "tri_speed",   "MT4 sin Y_lag + pulls"),
  extract_coef(d5,  "tri_speed",   "D5  con Y_lag + pulls"),
  # β₅ (inter_speed) — efecto en normales
  extract_coef(b2,  "inter_speed", "M2  sin Y_lag (benchmark)"),
  extract_coef(d1,  "inter_speed", "D1  con Y_lag"),
  # coeficiente de Y_lag mismo
  extract_coef(d1,  "Y_lag",       "D1  — persistencia Y"),
  extract_coef(d4,  "Y_lag",       "D4  — persistencia Y")
) %>%
  mutate(
    stars = case_when(
      pval < 0.01 ~ "***",
      pval < 0.05 ~ "**",
      pval < 0.10 ~ "*",
      TRUE        ~ ""
    ),
    resultado = sprintf("%+.3f%s (%.3f)", estimado, stars, se)
  )

# Tabla gt de estabilidad
tabla_gamma <- estabilidad %>%
  select(modelo, coef, resultado, pval) %>%
  mutate(
    coef = recode(coef,
                  "tri_speed"   = "γ  [r_t × A_speed × Crisis]",
                  "inter_speed" = "β₅ [r_t × A_speed]",
                  "Y_lag"       = "ρ  [Y_{t-1}]"
    )
  ) %>%
  gt(groupname_col = "coef") %>%
  tab_header(
    title    = "Estabilidad de coeficientes clave: con y sin Y_{t-1}",
    subtitle = "¿El sesgo de persistencia explica la falta de significatividad?"
  ) %>%
  cols_label(
    modelo    = "Especificación",
    resultado = "Estimado (SE)",
    pval      = "p-valor"
  ) %>%
  tab_style(
    style     = cell_fill(color = "#fde8e8"),
    locations = cells_body(rows = pval > 0.10)
  ) %>%
  tab_style(
    style     = cell_fill(color = "#e8f5e9"),
    locations = cells_body(rows = pval <= 0.10)
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) %>%
  tab_source_note(
    "Verde = p < 0.10. Rojo = p ≥ 0.10.
     Si γ cambia sustancialmente con Y_lag → especificación original sesgada.
     Si γ es estable → persistencia no explica la falta de significatividad."
  )

gtsave(tabla_gamma,
       here("reports", "figures", "tabla_gamma_stability.png"))
message("Guardada: tabla_gamma_stability.png")


# ── 6. Diagnóstico rápido en consola ─────────────────────────────────────────

message("\n=== DIAGNÓSTICO DE ESTABILIDAD ===")
message("\nγ (tri_speed):")
message(sprintf("  MT1 sin Y_lag : %+.3f (SE=%.3f, p=%.3f)",
                coef(bt1)["tri_speed"],
                sqrt(vcov(bt1)["tri_speed","tri_speed"]),
                2*pnorm(-abs(coef(bt1)["tri_speed"]/sqrt(vcov(bt1)["tri_speed","tri_speed"])))))
message(sprintf("  D4  con Y_lag : %+.3f (SE=%.3f, p=%.3f)",
                coef(d4)["tri_speed"],
                sqrt(vcov(d4)["tri_speed","tri_speed"]),
                2*pnorm(-abs(coef(d4)["tri_speed"]/sqrt(vcov(d4)["tri_speed","tri_speed"])))))

y_lag_coef <- coef(d1)["Y_lag"]
y_lag_se   <- sqrt(vcov(d1)["Y_lag","Y_lag"])
message(sprintf("\nCoeficiente de Y_lag en D1: %+.3f (SE=%.3f)", y_lag_coef, y_lag_se))
message("  Autocorrelación residual empírica en el modelo dinámico.")

message("\n10_dynamic_panel.R completado.")