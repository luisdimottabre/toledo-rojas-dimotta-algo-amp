# =============================================================================
# 05_panel_estimation_ext.R
# Estimación del modelo de panel con interacción algorítmica con ADICIONALES
#
# Modelo: Y_{it} = a*r_t + b*A_{it-1} + c*(r_t * A_{it-1}) + mu_i + lambda_t + e_{it}
#
# Y_{it}  = portfolio_equity_usd_q (flujos de portafolio de equity)
# r_t     = mp_shock (sorpresa de política monetaria EE.UU.)
# A_{it}  = A_speed_lag1 y A_herding_lag1 (proxies algorítmicas rezagadas)
# c       = coeficiente de amplificación (hipótesis principal)
#
# Robustez: variable dependiente alternativa (work760, Avdjiev et al.)
# Requiere haber corrido 03b_prep_external.R primero
# =============================================================================
library(tidyverse)
library(fixest)
library(here)

DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")

# ── Cargar panel extendido ────────────────────────────────────────────────────
# Muestra base: solo EME (regla del pipeline). panel_master_proxies_ext.csv
# incluye 19 EME + 11 AE desde la extensión del panel; sin este filtro, las
# robustez de Y alternativas (bank/total inflows) mezclaban ambos grupos.
panel_ext <- read_csv(file.path(DATA_PROC, "panel_master_proxies_ext.csv"),
                      show_col_types = FALSE) |>
  filter(country_group == "EME") |>
  mutate(
    period_id     = as.integer(factor(paste0(year, "-Q", quarter))),
    # Y original (benchmark)
    Y_equity      = portfolio_equity_usd_q / 1e9,
    # Y alternativas work760
    Y_bank        = bank_inflows_760,
    Y_total       = total_inflows_760,
    # NOTA: r_t_hf está en convención "negativo = expansivo, positivo = contractivo"
    # (2020Q1 = -0.474 refleja los recortes de emergencia de la Fed)
    # Se niega para que positivo = expansivo, consistente con la interpretación
    # económica estándar donde un shock positivo aumenta flujos hacia EMs
    r_t = -r_t_hf,
    inter_speed   = r_t * A_speed_lag1,
    inter_herding = r_t * A_herding_lag1,
    inter_speed_net   = r_t * A_speed_net_lag1,
    inter_herding_net = r_t * A_herding_net_lag1
  )

# ── Reestimar M2 y M3 con cada Y ─────────────────────────────────────────────

# Modelo de referencia (Y original)
m2_equity <- feols(Y_equity ~ r_t + A_speed_lag1 + inter_speed | iso3c,
                   data = filter(panel_ext, !is.na(Y_equity), !is.na(r_t)),
                   cluster = ~iso3c)

# Robustez con bank_inflows_760
m2_bank <- feols(Y_bank ~ r_t + A_speed_lag1 + inter_speed | iso3c,
                 data = filter(panel_ext, !is.na(Y_bank), !is.na(r_t)),
                 cluster = ~iso3c)

# Robustez con total_inflows_760
m2_total <- feols(Y_total ~ r_t + A_speed_lag1 + inter_speed | iso3c,
                  data = filter(panel_ext, !is.na(Y_total), !is.na(r_t)),
                  cluster = ~iso3c)

# ── Tabla comparativa ─────────────────────────────────────────────────────────
etable(m2_equity, m2_bank, m2_total,
       headers = c("Portfolio equity (BIS)", "Bank inflows (work760)", "Total inflows (work760)"),
       dict    = c(r_t           = "Shock MP (r_t_hf)",
                   A_speed_lag1  = "A_speed (t-1)",
                   inter_speed   = "r_t × A_speed (t-1)"),
       fitstat = c("n", "r2"),
       tex     = FALSE)