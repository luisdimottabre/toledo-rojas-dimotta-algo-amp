# =============================================================================
# D_confounding_analysis.R
# ¿La interacción r_t × A captura comportamiento algorítmico o un factor
# global omitido (GFC, carry, risk-off) correlacionado con los flujos BIS?
#
# El objeto de interés es γ: el coeficiente de r_t × A_{i,t-1}.
# La amenaza específica: r_t × A puede ser un proxy contaminado de
# r_t × (GFC, carry, risk-off, fundamentals).
#
# Cinco bloques:
#   D1 — Robustez incremental de γ a controles interactuados (test central)
#   D2 — Placebos: proxies sin contenido algorítmico
#   D3 — Oster (2019): δ crítico y bounds por selección sobre no observables
#   D4 — Descomposición de varianza de la interacción
#   D5 — Correlación de residuos del modelo base con candidatos a confounder
#
# Convención de signos:
#   r_t = -r_t_hf → positivo = expansivo (validado 2020Q1)
#
# Nota: FE de tiempo incompatible con r_t (var. solo temporal — Contract §3.3).
#       Pull factors van en un ÚNICO feols — no residualización (Contract §3.2).
#
# Input:  data/processed/panel_master_proxies.csv
# Output: reports/figures/D_tabla_d1_speed.png
#         reports/figures/D_tabla_d1_herding.png
#         reports/figures/D_tabla_d2_placebos.png
#         reports/figures/D_oster_bounds.png
#         reports/figures/D_tabla_d5_residuos.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")


# ── 0. Datos: SOLO EMEs (Contract §1.2) ──────────────────────────────────────

panel <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                  show_col_types = FALSE) %>%
  arrange(iso3c, year, quarter) %>%
  mutate(
    Y   = portfolio_equity_usd_q / 1e9,
    r_t = -r_t_hf,   # positivo = expansivo (validado 2020Q1)
    # Proxies: interacciones se construyen DESPUÉS de definir r_t (Contract §signos)
    inter_speed   = r_t * A_speed_lag1,
    inter_herding = r_t * A_herding_lag1,
    # Interacciones de r_t con candidatos a confounder:
    #   i_vix:    Global Financial Cycle (Miranda-Agrippino & Rey 2020)
    #   i_carry:  carry trade (tasa real doméstica, diferencial implícito vs. Fed)
    #   i_spread: risk-off / prima soberana
    #   i_fund:   índice compuesto de fundamentals (Fratzscher 2012)
    i_vix    = r_t * vix,
    i_carry  = r_t * real_interest_rate,
    i_spread = r_t * spread,
    i_fund   = r_t * fundamental_index
  ) %>%
  filter(country_group == "EME", !is.na(Y), !is.na(r_t))

message("Obs EME base: ", nrow(panel))
message("Países: ", n_distinct(panel$iso3c))
message("Obs con A_speed_lag1:   ", sum(!is.na(panel$A_speed_lag1)))
message("Obs con A_herding_lag1: ", sum(!is.na(panel$A_herding_lag1)))


# ═══════════════════════════════════════════════════════════════════════════════
# D1 — ROBUSTEZ INCREMENTAL DE γ A CONTROLES INTERACTUADOS
# ═══════════════════════════════════════════════════════════════════════════════
# Si γ (r_t × A) es estable a lo ancho de las columnas, el confounding por los
# canales testados queda formalmente descartado.
# Si γ colapsa al agregar r_t × VIX → el resultado era GFC disfrazado.
# ───────────────────────────────────────────────────────────────────────────────

# ── D1a: A_speed ─────────────────────────────────────────────────────────────

d1a_base  <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                   | iso3c, data = panel, cluster = ~iso3c)

d1a_vix   <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                      + vix + i_vix
                   | iso3c, data = panel, cluster = ~iso3c)

d1a_carry <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                      + real_interest_rate + i_carry
                   | iso3c, data = panel, cluster = ~iso3c)

d1a_risk  <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                      + spread + i_spread
                   | iso3c, data = panel, cluster = ~iso3c)

d1a_fund  <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                      + fundamental_index + i_fund
                   | iso3c, data = panel, cluster = ~iso3c)

d1a_full  <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                      + vix + i_vix
                      + real_interest_rate + i_carry
                      + spread + i_spread
                      + fundamental_index + i_fund
                   | iso3c, data = panel, cluster = ~iso3c)

message("\n=== D1a — A_speed: evolución de γ a lo ancho ===")
etable(d1a_base, d1a_vix, d1a_carry, d1a_risk, d1a_fund, d1a_full,
       keep = "inter_speed", tex = FALSE)

tab_d1a <- modelsummary(
  list(
    "Base (M2)"     = d1a_base,
    "+GFC (VIX)"    = d1a_vix,
    "+Carry"        = d1a_carry,
    "+Risk-off"     = d1a_risk,
    "+Fundamentals" = d1a_fund,
    "Saturado"      = d1a_full
  ),
  coef_map = c(
    "inter_speed"        = "γ: r_t × A_speed (t-1) ← INTERÉS",
    "r_t"                = "r_t (shock MP)",
    "A_speed_lag1"       = "A_speed (t-1)",
    "i_vix"              = "r_t × VIX",
    "i_carry"            = "r_t × Tasa real",
    "i_spread"           = "r_t × Spread",
    "i_fund"             = "r_t × Fundamentals"
  ),
  stars   = c("*" = .1, "**" = .05, "***" = .01),
  gof_map = c("nobs", "r.squared"),
  output  = "gt"
) %>%
  tab_header(
    title    = "D1a — Robustez de γ (A_speed) a controles interactuados",
    subtitle = "Criterio: γ estable a lo ancho → confounding por esos canales descartado"
  ) %>%
  tab_style(
    style     = cell_fill(color = "#eef4fb"),
    locations = cells_body(rows = 1)
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  cols_width(everything() ~ px(120)) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país en todos los modelos.
     r_t positivo = expansivo (validado 2020Q1). Confounders: VIX (GFC,
     Miranda-Agrippino & Rey 2020), tasa real doméstica (carry), spread
     soberano (risk-off), fundamental_index (Fratzscher 2012).
     Saturado: todos los confounders + sus interacciones con r_t."
  )

gtsave(tab_d1a, here("reports", "figures", "D_tabla_d1_speed.png"))
message("Guardada: D_tabla_d1_speed.png")


# ── D1b: A_herding ───────────────────────────────────────────────────────────
# Prioritario teóricamente: φ del modelo DSGE de Toledo (Prop. 3) mapea a
# A_herding. Y A_herding es conceptualmente pariente del GFC (sincronía con
# el movimiento global ≈ co-movimiento del ciclo financiero global) → este
# test es el más exigente del paper.

d1b_base  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                   | iso3c, data = panel, cluster = ~iso3c)

d1b_vix   <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                      + vix + i_vix
                   | iso3c, data = panel, cluster = ~iso3c)

d1b_carry <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                      + real_interest_rate + i_carry
                   | iso3c, data = panel, cluster = ~iso3c)

d1b_risk  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                      + spread + i_spread
                   | iso3c, data = panel, cluster = ~iso3c)

d1b_fund  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                      + fundamental_index + i_fund
                   | iso3c, data = panel, cluster = ~iso3c)

d1b_full  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                      + vix + i_vix
                      + real_interest_rate + i_carry
                      + spread + i_spread
                      + fundamental_index + i_fund
                   | iso3c, data = panel, cluster = ~iso3c)

message("\n=== D1b — A_herding: evolución de γ a lo ancho ===")
etable(d1b_base, d1b_vix, d1b_carry, d1b_risk, d1b_fund, d1b_full,
       keep = "inter_herding", tex = FALSE)

tab_d1b <- modelsummary(
  list(
    "Base (M3)"     = d1b_base,
    "+GFC (VIX)"    = d1b_vix,
    "+Carry"        = d1b_carry,
    "+Risk-off"     = d1b_risk,
    "+Fundamentals" = d1b_fund,
    "Saturado"      = d1b_full
  ),
  coef_map = c(
    "inter_herding"      = "γ: r_t × A_herding (t-1) ← INTERÉS",
    "r_t"                = "r_t (shock MP)",
    "A_herding_lag1"     = "A_herding (t-1)",
    "i_vix"              = "r_t × VIX",
    "i_carry"            = "r_t × Tasa real",
    "i_spread"           = "r_t × Spread",
    "i_fund"             = "r_t × Fundamentals"
  ),
  stars   = c("*" = .1, "**" = .05, "***" = .01),
  gof_map = c("nobs", "r.squared"),
  output  = "gt"
) %>%
  tab_header(
    title    = "D1b — Robustez de γ (A_herding) a controles interactuados",
    subtitle = "Test prioritario: φ (Toledo Prop. 3) mapea a A_herding. Discrimina herding algorítmico de co-movimiento global."
  ) %>%
  tab_style(
    style     = cell_fill(color = "#fef9e7"),
    locations = cells_body(rows = 1)
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  cols_width(everything() ~ px(120)) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país en todos los modelos.
     A_herding: correlación rolling 8Q entre Δ% país y benchmark global BIS.
     Identificación clave: r_t × A_herding sobrevive r_t × VIX si la sincronía
     BIS captura coordinación algorítmica y no solo el ciclo financiero global."
  )

gtsave(tab_d1b, here("reports", "figures", "D_tabla_d1_herding.png"))
message("Guardada: D_tabla_d1_herding.png")


# ═══════════════════════════════════════════════════════════════════════════════
# D2 — PLACEBOS: PROXIES SIN CONTENIDO ALGORÍTMICO
# ═══════════════════════════════════════════════════════════════════════════════
# Si la interacción con la falsa proxy replica γ, el mecanismo identificado
# no es específico al comportamiento algorítmico.
#
# P1 — Permutación aleatoria de A_speed (rompe estructura país × tiempo)
# P2 — bis_vol_adj estandarizado (volatilidad pura BIS, sin manada/velocidad)
#
# Criterio: P1 y P2 deben ser NO significativos. Replicar el A placebo
# de 05_panel_estimation.R con ambas proxies falsas en la misma tabla.
# ───────────────────────────────────────────────────────────────────────────────

set.seed(42)

panel_pl <- panel %>%
  filter(!is.na(A_speed_lag1)) %>%
  mutate(
    A_perm     = sample(A_speed_lag1, n(), replace = FALSE),
    A_vol      = as.numeric(scale(bis_vol_adj)),
    inter_perm = r_t * A_perm,
    inter_vol  = r_t * A_vol
  )

d2_real <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                 | iso3c, data = panel_pl, cluster = ~iso3c)

d2_perm <- feols(Y ~ r_t + A_perm + inter_perm
                 | iso3c, data = panel_pl, cluster = ~iso3c)

d2_vol  <- feols(Y ~ r_t + A_vol  + inter_vol
                 | iso3c, data = panel_pl, cluster = ~iso3c)

message("\n=== D2 — Placebos ===")
etable(d2_real, d2_perm, d2_vol, tex = FALSE)

tab_d2 <- modelsummary(
  list(
    "Real (A_speed)"        = d2_real,
    "Placebo — permutación" = d2_perm,
    "Placebo — volatilidad" = d2_vol
  ),
  coef_map = c(
    "inter_speed" = "r_t × A_speed (real)",
    "inter_perm"  = "r_t × A_speed (permutado)",
    "inter_vol"   = "r_t × Volatilidad BIS (pura)",
    "r_t"         = "r_t (shock MP)"
  ),
  stars   = c("*" = .1, "**" = .05, "***" = .01),
  gof_map = c("nobs", "r.squared"),
  output  = "gt"
) %>%
  tab_header(
    title    = "D2 — Tests de placebo: proxies sin contenido algorítmico",
    subtitle = "Criterio: placebos NO significativos → el resultado es específico al contenido de A_speed"
  ) %>%
  tab_style(
    style     = cell_fill(color = "#e8f5e9"),
    locations = cells_body(rows = 1)
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país. set.seed(42).
     Permutación: A_speed reasignada aleatoriamente entre observaciones
     (rompe la estructura país × tiempo, preservando la distribución marginal).
     Volatilidad: bis_vol_adj estandarizado — mide movimiento absoluto de activos
     BIS sin el componente de sincronía ni el z-score país-específico de A_speed."
  )

gtsave(tab_d2, here("reports", "figures", "D_tabla_d2_placebos.png"))
message("Guardada: D_tabla_d2_placebos.png")


# ═══════════════════════════════════════════════════════════════════════════════
# D3 — OSTER (2019): SELECCIÓN SOBRE NO OBSERVABLES
# ═══════════════════════════════════════════════════════════════════════════════
# ¿Cuánto deberían importar los no observables relativo a los observables
# para llevar γ a cero? δ ≥ 1 → resultado robusto (estándar Oster 2019).
#
# Fórmula analítica (Oster 2019, eq. 9):
#   δ_crítico = β̃ * (Rmax - R̃) / [(β̈ - β̃) * (R̃ - R̈)]
#   β* bajo δ=1: β̃ - (β̃ - β̈) * (Rmax - R̃) / (R̃ - R̈)
#
# donde β̈ / R̈ = modelo restringido (sin controles observables);
#       β̃ / R̃ = modelo controlado (d1a_full / d1b_full);
#       Rmax   = 1.3 × R̃ (recomendación Oster — conservadora).
#
# Condición de validez: ambos modelos deben estimarse sobre la MISMA muestra.
# Se crea panel_oster con obs completas en TODAS las variables de D1_full.
#
# Nota: se usa within R² (r2(m, "r2")) — el apropiado para modelos FE.
# ───────────────────────────────────────────────────────────────────────────────

panel_oster <- panel %>%
  filter(
    !is.na(A_speed_lag1), !is.na(A_herding_lag1),
    !is.na(vix), !is.na(real_interest_rate),
    !is.na(spread), !is.na(fundamental_index)
  )

message("\nObs en muestra Oster (completa en todas las vars): ", nrow(panel_oster))

# Modelos restringidos (sin controles) — misma muestra que los controlados
d3a_dot  <- feols(Y ~ r_t + A_speed_lag1   + inter_speed
                  | iso3c, data = panel_oster, cluster = ~iso3c)
d3b_dot  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                  | iso3c, data = panel_oster, cluster = ~iso3c)

# Modelos controlados — especificación saturada de D1
d3a_full <- feols(Y ~ r_t + A_speed_lag1   + inter_speed
                     + vix + i_vix + real_interest_rate + i_carry
                     + spread + i_spread + fundamental_index + i_fund
                  | iso3c, data = panel_oster, cluster = ~iso3c)
d3b_full <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                     + vix + i_vix + real_interest_rate + i_carry
                     + spread + i_spread + fundamental_index + i_fund
                  | iso3c, data = panel_oster, cluster = ~iso3c)

oster_delta <- function(m_dot, m_full, coef_name, Rmax_mult = 1.3, label) {
  beta_dot   <- coef(m_dot)[coef_name]
  beta_tilde <- coef(m_full)[coef_name]
  r2_dot     <- r2(m_dot,  "r2")
  r2_tilde   <- r2(m_full, "r2")
  r2_max     <- Rmax_mult * r2_tilde

  # Controles no mueven el coeficiente → δ = Inf → trivialmente robusto
  if (abs(beta_dot - beta_tilde) < 1e-10) {
    message(sprintf("[%s] beta no se mueve con controles → δ = Inf (robusto)", label))
    return(tibble(
      proxy = label, beta_dot = round(beta_dot, 4), beta_tilde = round(beta_tilde, 4),
      r2_dot = round(r2_dot, 4), r2_tilde = round(r2_tilde, 4), r2_max = round(r2_max, 4),
      beta_star_d1 = round(beta_dot, 4), delta_critico = Inf, diagnostico = "ROBUSTO (δ=Inf)"
    ))
  }

  beta_star <- beta_tilde -
    (beta_tilde - beta_dot) * (r2_max - r2_tilde) / (r2_tilde - r2_dot)

  delta_crit <- (beta_tilde * (r2_max - r2_tilde)) /
                ((beta_dot - beta_tilde) * (r2_tilde - r2_dot))

  diag <- case_when(
    abs(delta_crit) >= 1  ~ "ROBUSTO (δ≥1)",
    abs(delta_crit) >= .5 ~ "MODERADO (δ∈[.5,1))",
    TRUE                  ~ "FRÁGIL (δ<0.5)"
  )

  message(sprintf("\n=== Oster [%s] ===", label))
  message(sprintf("  β̈ sin controles:  %+.4f  |  R̈²: %.4f", beta_dot,   r2_dot))
  message(sprintf("  β̃ con controles:  %+.4f  |  R̃²: %.4f", beta_tilde, r2_tilde))
  message(sprintf("  Rmax (%.1f×R̃²):    %.4f", Rmax_mult, r2_max))
  message(sprintf("  β* bajo δ=1:       %+.4f", beta_star))
  message(sprintf("  δ crítico (β*=0):  %+.4f  → %s", delta_crit, diag))

  tibble(
    proxy         = label,
    beta_dot      = round(beta_dot, 4),
    beta_tilde    = round(beta_tilde, 4),
    r2_dot        = round(r2_dot, 4),
    r2_tilde      = round(r2_tilde, 4),
    r2_max        = round(r2_max, 4),
    beta_star_d1  = round(beta_star, 4),
    delta_critico = round(delta_crit, 4),
    diagnostico   = diag
  )
}

oster_speed   <- oster_delta(d3a_dot, d3a_full, "inter_speed",   label = "A_speed")
oster_herding <- oster_delta(d3b_dot, d3b_full, "inter_herding", label = "A_herding")

tab_oster <- bind_rows(oster_speed, oster_herding) %>%
  gt() %>%
  tab_header(
    title    = "D3 — Oster (2019): robustez a selección sobre no observables",
    subtitle = "δ crítico ≥ 1 → los no observables deberían pesar MÁS que los observables para anular γ"
  ) %>%
  cols_label(
    proxy         = "Proxy",
    beta_dot      = "β̈ (sin controles)",
    beta_tilde    = "β̃ (con controles)",
    r2_dot        = "R̈² (sin)",
    r2_tilde      = "R̃² (con)",
    r2_max        = "Rmax (1.3×R̃²)",
    beta_star_d1  = "β* bajo δ=1",
    delta_critico = "δ crítico",
    diagnostico   = "Diagnóstico"
  ) %>%
  tab_style(
    style = cell_fill(color = "#e8f5e9"),
    locations = cells_body(rows = str_detect(diagnostico, "ROBUSTO"))
  ) %>%
  tab_style(
    style = cell_fill(color = "#fff8e1"),
    locations = cells_body(rows = str_detect(diagnostico, "MODERADO"))
  ) %>%
  tab_style(
    style = cell_fill(color = "#fde8e8"),
    locations = cells_body(rows = str_detect(diagnostico, "FRÁGIL"))
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(columns = c(delta_critico, diagnostico))
  ) %>%
  tab_source_note(
    "Oster (2019) J. Business & Economic Statistics. Fórmula analítica (eq. 9).
     Modelo sin controles: especificación base (M2/M3). Con controles: saturado D1_full
     (+VIX, carry, spread, fundamentals y sus interacciones con r_t). Misma muestra en
     ambos modelos (obs. completas en todas las variables). R² within (feols).
     Rmax = 1.3×R̃² (recomendación conservadora Oster). β*: bound de γ bajo δ=1."
  )

gtsave(tab_oster, here("reports", "figures", "D_oster_bounds.png"))
message("Guardada: D_oster_bounds.png")


# ═══════════════════════════════════════════════════════════════════════════════
# D4 — DESCOMPOSICIÓN DE VARIANZA DE LA INTERACCIÓN
# ═══════════════════════════════════════════════════════════════════════════════
# ¿Qué fracción de la variación within de r_t × A es atribuible a las
# interacciones con confounders observables?
# R² alto (>0.50) → r_t × A es recombinación de interacciones de confounder.
# R² bajo (<0.30) → la proxy tiene contenido propio más allá de esos factores.
# ───────────────────────────────────────────────────────────────────────────────

panel_d4 <- panel %>%
  filter(!is.na(inter_speed), !is.na(inter_herding),
         !is.na(i_vix), !is.na(i_carry), !is.na(i_spread), !is.na(i_fund))

aux_speed   <- feols(inter_speed   ~ i_vix + i_carry + i_spread + i_fund
                     | iso3c, data = panel_d4)
aux_herding <- feols(inter_herding ~ i_vix + i_carry + i_spread + i_fund
                     | iso3c, data = panel_d4)

r2_s <- round(r2(aux_speed,   "r2"), 4)
r2_h <- round(r2(aux_herding, "r2"), 4)

message("\n=== D4 — Descomposición de varianza ===")
message(sprintf("  R² (inter_speed   ~ confounder interactions + FE): %.4f  →  %s",
                r2_s, if_else(r2_s < .30, "OK: contenido propio", "⚠ Revisar")))
message(sprintf("  R² (inter_herding ~ confounder interactions + FE): %.4f  →  %s",
                r2_h, if_else(r2_h < .30, "OK: contenido propio", "⚠ Revisar")))
message("  Criterio: R² > 0.50 → preocupación; R² < 0.30 → contenido propio de la proxy")
message("  Obs. en D4: ", nrow(panel_d4))


# ═══════════════════════════════════════════════════════════════════════════════
# D5 — CORRELACIÓN DE RESIDUOS CON CANDIDATOS A CONFOUNDER
# ═══════════════════════════════════════════════════════════════════════════════
# Si el modelo base (M2/M3) deja estructura omitida visible, los residuos
# correlacionarán con los confounders en niveles.
# Bajo identificación limpia, corr(ε̂, confounder) ≈ 0.
# |corr| > 0.15 señala estructura omitida → agregar como nivel en la ecuación.
# ───────────────────────────────────────────────────────────────────────────────

resid_speed <- panel %>%
  filter(!is.na(inter_speed)) %>%
  mutate(resid = resid(d1a_base))

resid_herding <- panel %>%
  filter(!is.na(inter_herding)) %>%
  mutate(resid = resid(d1b_base))

corr_s <- resid_speed %>%
  summarise(across(c(vix, real_interest_rate, spread, fundamental_index),
                   ~ round(cor(resid, ., use = "complete.obs"), 4))) %>%
  pivot_longer(everything(), names_to = "confounder", values_to = "corr_speed")

corr_h <- resid_herding %>%
  summarise(across(c(vix, real_interest_rate, spread, fundamental_index),
                   ~ round(cor(resid, ., use = "complete.obs"), 4))) %>%
  pivot_longer(everything(), names_to = "confounder", values_to = "corr_herding")

corr_df <- left_join(corr_s, corr_h, by = "confounder") %>%
  mutate(
    confounder = case_when(
      confounder == "vix"                ~ "VIX (Global Financial Cycle)",
      confounder == "real_interest_rate" ~ "Tasa real doméstica (Carry)",
      confounder == "spread"             ~ "Spread soberano (Risk-off)",
      confounder == "fundamental_index"  ~ "Índice fundamentals (Fratzscher)",
      TRUE                               ~ confounder
    ),
    flag = if_else(abs(corr_speed) > .15 | abs(corr_herding) > .15, "⚠", "")
  )

message("\n=== D5 — Correlaciones de residuos ===")
print(corr_df)
message("(|corr| > 0.15 = estructura omitida potencial → agregar como nivel al feols)")

tab_d5 <- corr_df %>%
  select(-flag) %>%
  gt() %>%
  tab_header(
    title    = "D5 — Correlación de residuos del modelo base con candidatos a confounder",
    subtitle = "Residuos de M2 (A_speed) y M3 (A_herding). |corr| > 0.15 = estructura omitida"
  ) %>%
  cols_label(
    confounder   = "Confounder",
    corr_speed   = "Corr(ε̂_speed, ·)",
    corr_herding = "Corr(ε̂_herding, ·)"
  ) %>%
  fmt_number(columns = c(corr_speed, corr_herding), decimals = 4) %>%
  tab_style(
    style     = cell_fill(color = "#fde8e8"),
    locations = cells_body(rows = abs(corr_speed) > .15 | abs(corr_herding) > .15)
  ) %>%
  tab_style(
    style     = cell_fill(color = "#e8f5e9"),
    locations = cells_body(rows = abs(corr_speed) <= .15 & abs(corr_herding) <= .15)
  ) %>%
  tab_source_note(
    "FE de país demean aplicado por feols. Residuos within-country.
     |corr| > 0.15: agregar el confounder como nivel (no interacción) al feols base
     y verificar si γ cambia — controlar en la ecuación, nunca residualizar (Contract §3.2)."
  )

gtsave(tab_d5, here("reports", "figures", "D_tabla_d5_residuos.png"))
message("Guardada: D_tabla_d5_residuos.png")


# ── Resumen final ─────────────────────────────────────────────────────────────

message("\n=== RESUMEN D_confounding_analysis.R ===")
message("D1a — A_speed:   D_tabla_d1_speed.png")
message("D1b — A_herding: D_tabla_d1_herding.png   ← test prioritario (Toledo Prop. 3)")
message("D2  — Placebos:  D_tabla_d2_placebos.png")
message("D3  — Oster:     D_oster_bounds.png")
message("D4  — Varianza:  impreso en consola")
message("D5  — Residuos:  D_tabla_d5_residuos.png")
message("\nD_confounding_analysis.R completado.")
