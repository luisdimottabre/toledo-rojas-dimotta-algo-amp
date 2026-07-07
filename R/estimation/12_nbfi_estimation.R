# =============================================================================
# 12_nbfi_estimation.R
# Estimación de flujos NBFI por sub-muestra (EME, AE, combinado)
#
# Motivación: las proxies algorítmicas se construyen sobre BIS LBS totales
# (bancos + NBFI) por continuidad histórica. Este script valida si el efecto
# de amplificación se concentra en el sector NBFI — el canal algorítmico
# dominante post-Volcker Rule (2013).
#
# Y_nbfi     = Δ activos NBFI (USD bn, trimestral) — flujo hacia el país
# Y_nbfi_net = Δ NBFI neto (assets − liabilities, USD bn) — posición neta
# nbfi_share = NBFI_assets / total_assets (rezagada 1 período)
# r_t        = sorpresa MP HF (USMPD, positivo = expansivo — misma conv. que 05)
# Proxies    = A_speed_lag1, A_herding_lag1 (panel principal, total assets)
#
# Modelos:
#   N1 — Baseline NBFI: Y_nbfi ~ r_t | iso3c
#   N2 — Speed:         + A_speed_lag1 + r_t × A_speed_lag1
#   N3 — Herding:       + A_herding_lag1 + r_t × A_herding_lag1
#   N4 — Ambas proxies
#   N5 — Neto:          Y_nbfi_net ~ r_t + A_speed_lag1 + interacción
#   N6 — NBFI share:    Y_nbfi ~ r_t + nbfi_share_lag1 + r_t × nbfi_share_lag1
#
# Sub-muestras: EME (muestra principal), AE (falsificación), combinado
# Robustez:     post-2013 (NBFI dominante como canal algorítmico)
#
# Input:  data/interim/lbs_panel_clean.csv
#         data/processed/panel_master_proxies.csv
# Output: reports/figures/12_*.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_INTERIM <- here("data", "interim")
DATA_PROC    <- here("data", "processed")
FIGURES_DIR  <- here("reports", "figures")


# ── 1. Construir Y_nbfi desde BIS LBS ─────────────────────────────────────────
# OBS_VALUE = stock de activos/pasivos (USD millones, convención BIS).
# Flujo trimestral = Δ stock = OBS_VALUE_t − OBS_VALUE_{t-1}.
# Lag via merge explícito por trimestre anterior (evita ambigüedad plm::lag).

lbs <- read_csv(file.path(DATA_INTERIM, "lbs_panel_clean.csv"),
                show_col_types = FALSE)

nbfi_assets <- lbs %>%
  filter(sector == "nbfi", position == "assets") %>%
  select(iso3c, year, quarter, nbfi_assets = OBS_VALUE)

nbfi_liab <- lbs %>%
  filter(sector == "nbfi", position == "liabilities") %>%
  select(iso3c, year, quarter, nbfi_liab = OBS_VALUE)

total_assets <- lbs %>%
  filter(sector == "total", position == "assets") %>%
  select(iso3c, year, quarter, total_assets = OBS_VALUE)

# Lag explícito: join con el trimestre anterior
prev_quarter_keys <- function(df) {
  df %>% mutate(
    prev_year = if_else(quarter == 1L, year - 1L, year),
    prev_q    = if_else(quarter == 1L, 4L, as.integer(quarter) - 1L)
  )
}

nbfi_assets <- nbfi_assets %>%
  prev_quarter_keys() %>%
  left_join(
    nbfi_assets %>% select(iso3c, year, quarter, nbfi_assets_lag = nbfi_assets),
    by = c("iso3c", "prev_year" = "year", "prev_q" = "quarter")
  ) %>%
  select(-prev_year, -prev_q)

nbfi_liab <- nbfi_liab %>%
  prev_quarter_keys() %>%
  left_join(
    nbfi_liab %>% select(iso3c, year, quarter, nbfi_liab_lag = nbfi_liab),
    by = c("iso3c", "prev_year" = "year", "prev_q" = "quarter")
  ) %>%
  select(-prev_year, -prev_q)

# Materializar nbfi_share antes del self-join (. %>% falla en left_join)
nbfi_share_base <- nbfi_assets %>%
  select(iso3c, year, quarter, nbfi_assets) %>%
  left_join(total_assets, by = c("iso3c", "year", "quarter")) %>%
  mutate(nbfi_share = nbfi_assets / total_assets)

nbfi_share_data <- nbfi_share_base %>%
  prev_quarter_keys() %>%
  left_join(
    nbfi_share_base %>% select(iso3c, year, quarter, nbfi_share_lag1 = nbfi_share),
    by = c("iso3c", "prev_year" = "year", "prev_q" = "quarter")
  ) %>%
  # Solo la clave + el rezago: nbfi_assets/total_assets heredados de
  # nbfi_share_base NO deben sobrevivir, o colisionan (.x/.y) con la
  # columna nbfi_assets del panel principal en el join de más abajo,
  # y mutate() termina resolviendo `nbfi_assets` contra el objeto
  # global del mismo nombre en vez de la columna (data.frame - vector
  # -> "argumento no-numérico para operador binario").
  select(iso3c, year, quarter, nbfi_share_lag1)

nbfi_panel <- nbfi_assets %>%
  left_join(nbfi_liab %>% select(iso3c, year, quarter, nbfi_liab, nbfi_liab_lag),
            by = c("iso3c", "year", "quarter")) %>%
  left_join(nbfi_share_data, by = c("iso3c", "year", "quarter")) %>%
  mutate(
    Y_nbfi     = (nbfi_assets - nbfi_assets_lag) / 1000,
    Y_nbfi_net = ((nbfi_assets - nbfi_liab) - (nbfi_assets_lag - nbfi_liab_lag)) / 1000
  ) %>%
  filter(!is.na(Y_nbfi))


# ── 2. Merge con panel principal ───────────────────────────────────────────────
# Trae: r_t, proxies algorítmicas, controles macro, country_group

panel_main <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                       show_col_types = FALSE) %>%
  mutate(r_t = -r_t_hf)

panel <- nbfi_panel %>%
  inner_join(
    panel_main %>% select(
      iso3c, year, quarter, r_t, country_group,
      A_speed_lag1, A_herding_lag1,
      vix, gdp_growth, ca_gdp
    ),
    by = c("iso3c", "year", "quarter")
  ) %>%
  mutate(
    inter_speed   = r_t * A_speed_lag1,
    inter_herding = r_t * A_herding_lag1,
    inter_nbfi    = r_t * nbfi_share_lag1,
    crisis_d      = as.integer(vix > 30)
  ) %>%
  filter(!is.na(r_t), !is.na(A_speed_lag1))


# ── 3. Diagnóstico de cobertura ────────────────────────────────────────────────

message("\n=== COBERTURA NBFI ===")
cobertura <- panel %>%
  group_by(country_group) %>%
  summarise(
    n_paises  = n_distinct(iso3c),
    n_obs     = n(),
    na_nbfi   = mean(is.na(Y_nbfi)),
    na_net    = mean(is.na(Y_nbfi_net)),
    na_share  = mean(is.na(nbfi_share_lag1)),
    .groups   = "drop"
  )
print(cobertura)

message("\nDistribución temporal:")
panel %>%
  group_by(year) %>%
  summarise(n = n(), .groups = "drop") %>%
  filter(year %% 4 == 0) %>%
  print()


# ── 4. Función auxiliar: estimar set completo de modelos ──────────────────────

estimar_set <- function(data, label) {

  n_paises <- n_distinct(data$iso3c)
  n_obs    <- nrow(data)
  message(sprintf("\n[%s] N países: %d | Obs: %d", label, n_paises, n_obs))

  if (n_paises < 5) {
    message("  Menos de 5 países — omitiendo estimación.")
    return(NULL)
  }

  n1 <- feols(Y_nbfi ~ r_t | iso3c,
              data = data, cluster = ~iso3c)

  n2 <- feols(Y_nbfi ~ r_t + A_speed_lag1 + inter_speed | iso3c,
              data = data, cluster = ~iso3c)

  n3 <- feols(Y_nbfi ~ r_t + A_herding_lag1 + inter_herding | iso3c,
              data = data, cluster = ~iso3c)

  n4 <- feols(Y_nbfi ~ r_t + A_speed_lag1 + A_herding_lag1 +
                inter_speed + inter_herding | iso3c,
              data = data, cluster = ~iso3c)

  n5 <- feols(Y_nbfi_net ~ r_t + A_speed_lag1 + inter_speed | iso3c,
              data = filter(data, !is.na(Y_nbfi_net)), cluster = ~iso3c)

  n6 <- if (sum(!is.na(data$nbfi_share_lag1)) > 50) {
    feols(Y_nbfi ~ r_t + nbfi_share_lag1 + inter_nbfi | iso3c,
          data = filter(data, !is.na(nbfi_share_lag1)), cluster = ~iso3c)
  } else {
    message("  N6 omitido: cobertura nbfi_share insuficiente.")
    NULL
  }

  list(n1 = n1, n2 = n2, n3 = n3, n4 = n4, n5 = n5, n6 = n6,
       label = label, n_paises = n_paises)
}

panel_eme <- panel %>% filter(country_group == "EME")
panel_ae  <- panel %>% filter(country_group == "AE")
panel_all <- panel

# NOTA: panel_post no se construye. La cobertura BIS NBFI empieza en ~2014,
# por lo que filter(year >= 2013) produce exactamente el mismo panel que panel_all.
# La robustez post-2013 es redundante con el Combinado.
message(sprintf("\nRango temporal del panel NBFI: %d–%d (N=30, todos post-2013)",
                min(panel$year), max(panel$year)))

res_eme <- estimar_set(panel_eme, "EME")
res_ae  <- estimar_set(panel_ae,  "AE")
res_all <- estimar_set(panel_all, "Combinado")


# ── 5. Etable de diagnóstico rápido ───────────────────────────────────────────

coef_dict <- c(
  r_t             = "Shock MP (r_t)",
  A_speed_lag1    = "A_speed (t-1)",
  inter_speed     = "r_t × A_speed (t-1)",
  A_herding_lag1  = "A_herding (t-1)",
  inter_herding   = "r_t × A_herding (t-1)",
  nbfi_share_lag1 = "NBFI share (t-1)",
  inter_nbfi      = "r_t × NBFI share (t-1)"
)

message("\n=== EME — Modelos NBFI ===")
etable(res_eme$n1, res_eme$n2, res_eme$n3, res_eme$n4,
       dict = coef_dict, fitstat = c("n", "r2"), tex = FALSE)

message("\n=== AE — Modelos NBFI ===")
if (!is.null(res_ae))
  etable(res_ae$n1, res_ae$n2, res_ae$n3, res_ae$n4,
         dict = coef_dict, fitstat = c("n", "r2"), tex = FALSE)

message("\n=== Combinado — Modelos NBFI ===")
etable(res_all$n1, res_all$n2, res_all$n3, res_all$n4,
       dict = coef_dict, fitstat = c("n", "r2"), tex = FALSE)


# ── 6. Tabla formal: EME vs AE vs Combinado (N2 — A_speed) ───────────────────

modelos_n2 <- list()
modelos_n2[["EME"]]       <- res_eme$n2
modelos_n2[["AE"]]        <- if (!is.null(res_ae))  res_ae$n2  else NULL
modelos_n2[["Combinado"]] <- res_all$n2
modelos_n2 <- Filter(Negate(is.null), modelos_n2)

tabla_n2 <- modelsummary(
  modelos_n2,
  coef_rename = coef_dict,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "Flujos NBFI y transmisión monetaria — N2 (A_speed)",
    subtitle = "Variable dependiente: Δ activos NBFI (USD bn, trimestral)"
  ) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país absorbidos.
     Y = cambio trimestral en activos NBFI (BIS LBS). r_t: positivo = expansivo.
     Nota: coeficientes AE presentan magnitudes aberrantes por heterogeneidad de escala
     en stocks NBFI (USA/GBR >> resto de AEs). Interpretación AE restringida a N1–N4."
  )

gtsave(tabla_n2, file.path(FIGURES_DIR, "12_tabla_nbfi_speed.png"))
message("Guardada: 12_tabla_nbfi_speed.png")


# ── 7. Tabla formal: EME vs AE vs Combinado (N3 — A_herding) ─────────────────

modelos_n3 <- list()
modelos_n3[["EME"]]       <- res_eme$n3
modelos_n3[["AE"]]        <- if (!is.null(res_ae)) res_ae$n3 else NULL
modelos_n3[["Combinado"]] <- res_all$n3
modelos_n3 <- Filter(Negate(is.null), modelos_n3)

tabla_n3 <- modelsummary(
  modelos_n3,
  coef_rename = coef_dict,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "Flujos NBFI y transmisión monetaria — N3 (A_herding)",
    subtitle = "Variable dependiente: Δ activos NBFI (USD bn, trimestral)"
  ) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país absorbidos.
     Y = cambio trimestral en activos NBFI (BIS LBS). r_t: positivo = expansivo.
     Nota: coeficientes AE presentan magnitudes aberrantes por heterogeneidad de escala
     en stocks NBFI (USA/GBR >> resto de AEs). Interpretación AE restringida a N1–N4."
  )

gtsave(tabla_n3, file.path(FIGURES_DIR, "12_tabla_nbfi_herding.png"))
message("Guardada: 12_tabla_nbfi_herding.png")


# ── 8. Tabla NBFI share (N6) ──────────────────────────────────────────────────

modelos_n6 <- list()
modelos_n6[["EME"]]       <- res_eme$n6
modelos_n6[["AE"]]        <- if (!is.null(res_ae)) res_ae$n6 else NULL
modelos_n6[["Combinado"]] <- res_all$n6
modelos_n6 <- Filter(Negate(is.null), modelos_n6)

if (length(modelos_n6) > 0) {
  tabla_n6 <- modelsummary(
    modelos_n6,
    coef_rename = coef_dict,
    stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
    gof_map     = c("nobs", "r.squared"),
    output      = "gt"
  ) %>%
    tab_header(
      title    = "Flujos NBFI y transmisión monetaria — N6 (NBFI share)",
      subtitle = "Variable dependiente: Δ activos NBFI (USD bn). Proxy: NBFI share (t-1)"
    ) %>%
    tab_source_note(
      "SE clusterizados a nivel país. FE de país absorbidos.
       NBFI share = activos NBFI / activos totales BIS (t-1).
       Nota: coeficientes AE presentan magnitudes aberrantes (±1000 USD bn) por heterogeneidad
       de escala en stocks NBFI (USA/GBR >> resto). Interpretación AE restringida a N1–N4."
    )

  gtsave(tabla_n6, file.path(FIGURES_DIR, "12_tabla_nbfi_share.png"))
  message("Guardada: 12_tabla_nbfi_share.png")
}


# ── 9. Gráfico: comparación coeficiente r_t × A_speed por sub-muestra ─────────

extraer_coef <- function(modelo, coef_name, label) {
  if (is.null(modelo)) return(NULL)
  cf  <- coef(modelo)
  if (!coef_name %in% names(cf)) return(NULL)
  ses <- sqrt(diag(vcov(modelo)))
  tibble(
    muestra  = label,
    estimado = cf[coef_name],
    se       = ses[coef_name],
    ci_low   = estimado - 1.645 * se,
    ci_high  = estimado + 1.645 * se
  )
}

comparacion <- bind_rows(
  extraer_coef(res_eme$n2,  "inter_speed", "EME"),
  extraer_coef(res_ae$n2,   "inter_speed", "AE"),
  extraer_coef(res_all$n2,  "inter_speed", "Combinado")
)

if (nrow(comparacion) > 0) {
  p_comp <- ggplot(comparacion,
                   aes(x = muestra, y = estimado,
                       ymin = ci_low, ymax = ci_high)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    geom_errorbar(width = 0.2, color = "#2166ac", linewidth = 0.9) +
    geom_point(size = 3, color = "#2166ac") +
    labs(
      title    = "Coeficiente de amplificación γ: flujos NBFI por sub-muestra",
      subtitle = "r_t × A_speed (t-1) | IC 90% | FE país | SE clusterizados",
      x        = NULL,
      y        = "Estimado (USD bn por unidad de A_speed)",
      caption  = "Variable dependiente: Δ activos NBFI. EME = muestra principal del paper."
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(FIGURES_DIR, "12_fig_gamma_nbfi_comparacion.png"),
         p_comp, width = 7, height = 5, dpi = 150)
  message("Guardada: 12_fig_gamma_nbfi_comparacion.png")
}


# ── 10. Resumen de hallazgos en consola ────────────────────────────────────────

message("\n=== RESUMEN: INTERACCIÓN r_t × A_speed EN FLUJOS NBFI ===")
message(sprintf("  %-12s  coef = %+.3f  (SE = %.3f)",
                "EME",       coef(res_eme$n2)["inter_speed"],
                sqrt(vcov(res_eme$n2)["inter_speed", "inter_speed"])))
if (!is.null(res_ae))
  message(sprintf("  %-12s  coef = %+.3f  (SE = %.3f)",
                  "AE",      coef(res_ae$n2)["inter_speed"],
                  sqrt(vcov(res_ae$n2)["inter_speed", "inter_speed"])))
message(sprintf("  %-12s  coef = %+.3f  (SE = %.3f)",
                "Combinado", coef(res_all$n2)["inter_speed"],
                sqrt(vcov(res_all$n2)["inter_speed", "inter_speed"])))

message("\n12_nbfi_estimation.R completado.")
