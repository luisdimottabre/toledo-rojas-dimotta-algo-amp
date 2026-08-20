# =============================================================================
# 17_triple_herding_push_factors.R
#
# Extensión de 08_triple_interaccion.R (NO lo modifica): corre la triple
# interacción de A_herding x Crisis con push/pull factors (VIX, GDP growth,
# CA/GDP) absorbidos en el MISMO feols(). Esta es la especificación que el
# paper (Tabla 3, columna "Triple + push") cita con gamma = -11.062, pero que
# nunca se corrio: en 08_triple_interaccion.R, MT4 (pull factors) esta armado
# sobre A_speed, no sobre A_herding, y no tiene el termino tri_herding. El
# -11.062 que quedo en el paper es en realidad el gamma de MT3 (A_speed y
# A_herding juntas, SIN push factors), empalmado por error con los controles
# de MT4 al armar la tabla.
#
# Convención de signos:
#   r_t = -r_t_hf -> positivo = expansivo (validado 2020Q1, igual que 08)
#   Crisis_t = I(VIX > 30)
#
# Input:  data/processed/panel_master_proxies.csv
#         (producido por 02b_merge_panel_extended.R + 03_build_proxies.R,
#          el mismo input que usa 08_triple_interaccion.R)
# Output: reports/figures/17_tabla_triple_herding_push.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")


# ── 1. Cargar y preparar (idéntico a 08_triple_interaccion.R) ─────────────────

panel <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                  show_col_types = FALSE) %>%
  filter(country_group == "EME") %>%
  mutate(
    Y   = portfolio_equity_usd_q / 1e9,
    r_t = -r_t_hf,
    crisis_d = as.integer(vix > 30),

    r_crisis          = r_t * crisis_d,
    A_herding_crisis  = A_herding_lag1 * crisis_d,
    inter_herding     = r_t * A_herding_lag1,
    tri_herding       = r_t * A_herding_lag1 * crisis_d
  ) %>%
  filter(!is.na(Y), !is.na(r_t))

message("Obs disponibles: ", nrow(panel))
message("  Crisis  (VIX>30):    ", sum(panel$crisis_d == 1))
message("  Normales:            ", sum(panel$crisis_d == 0))
message("  A_herding_lag1 no-NA:", sum(!is.na(panel$A_herding_lag1)))


# ── 2. MT2 (benchmark, sin push) y MT5 (con push/pull factors) ────────────────
#
# MT2 replica exactamente el modelo de 08_triple_interaccion.R (gamma = -9.581)
# — se re-estima acá solo como chequeo de consistencia sobre este mismo objeto
# panel, no para reemplazar la tabla original de 08.
#
# MT5 agrega gdp_growth, ca_gdp y vix (push/pull factors) al MISMO feols que
# MT2 — sin residualización en dos etapas — para testear si gamma (tri_herding)
# sobrevive controlando por fundamentals domésticos y por el nivel continuo del
# VIX, más allá del régimen binario Crisis_t.

mt2_check <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel,
  cluster = ~iso3c
)

mt5 <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding +
    gdp_growth + ca_gdp + vix | iso3c,
  data    = panel,
  cluster = ~iso3c
)

message("\nMT2 (check, sin push)  gamma = ", sprintf("%+.3f", coef(mt2_check)["tri_herding"]),
        "  SE = ", sprintf("%.3f", sqrt(vcov(mt2_check)["tri_herding", "tri_herding"])),
        "  N = ", nobs(mt2_check))
message("MT5 (con push factors) gamma = ", sprintf("%+.3f", coef(mt5)["tri_herding"]),
        "  SE = ", sprintf("%.3f", sqrt(vcov(mt5)["tri_herding", "tri_herding"])),
        "  N = ", nobs(mt5))


# ── 3. Tabla ────────────────────────────────────────────────────────────────

coef_labels <- c(
  "r_t"              = "Shock MP  (β₁)",
  "crisis_d"         = "Crisis  (β₂)",
  "r_crisis"         = "r_t × Crisis  (β₃)",
  "A_herding_lag1"   = "A_herding (t-1)  (b)",
  "A_herding_crisis" = "A_herding (t-1) × Crisis  (β₄)",
  "inter_herding"    = "r_t × A_herding (t-1)  (β₅)",
  "tri_herding"      = "r_t × A_herding (t-1) × Crisis  [γ]",
  "gdp_growth"       = "Crecimiento PBI",
  "ca_gdp"           = "Cuenta corriente / PBI",
  "vix"              = "VIX"
)

tabla_mt5 <- modelsummary(
  list(
    "MT2 — Herding (check)" = mt2_check,
    "MT5 — Herding + push"  = mt5
  ),
  coef_rename = coef_labels,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "Triple interacción A_herding × Crisis con push/pull factors",
    subtitle = "Extensión de 08_triple_interaccion.R — completa la especificación 'Triple + push' citada en el paper"
  ) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país absorbidos en ambos modelos.
     Crisis = VIX>30 (estrés financiero global). Convención r_t: positivo = expansivo.
     MT2 replica el benchmark de 08_triple_interaccion.R (sin push factors) como
     chequeo de consistencia. MT5 agrega gdp_growth + ca_gdp + vix en el MISMO
     feols (no en dos etapas) — es la especificación 'Triple + push' del paper."
  )

gtsave(tabla_mt5,
       here("reports", "figures", "17_tabla_triple_herding_push.png"))

message("\n17_triple_herding_push_factors.R completado.")
