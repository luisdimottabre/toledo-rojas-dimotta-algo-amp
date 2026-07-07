# =============================================================================
# E_triple_confounding.R
# ¿Las triples interacciones r_t × A × Crisis_t capturan amplificación
# algorítmica en crisis, o un confounder (GFC, risk-off, fundamentals)
# correlacionado con las proxies durante períodos de estrés?
#
# Resultados centrales a defender:
#   γ_speed   = r_t × A_speed × Crisis_t   (A_speed, no significativo)
#   γ_herding = r_t × A_herding × Crisis_t (A_herding, −9.510** — el resultado)
#   Crisis: VIX > 30 (consistente con B, C y 11_tabla_eme_vs_ae_triple.R)
#
# Bloques E1–E3: A_speed (referencia, no significativo)
# Bloques E4–E6: A_herding (resultado central — −9.510**)
#
# Cada bloque:
#   Ex_subsample — submuestra VIX>30: test directo sin triples competidoras
#   Ex_triple    — muestra completa + r_t × confounder × Crisis secuencialmente
#   Ex_oster     — Oster (2019) bounds para γ del triple modelo
#
# Convención de signos:
#   r_t = -r_t_hf → positivo = expansivo (validado 2020Q1)
#   Crisis_t = I(VIX > 30)
#
# Input:  data/processed/panel_master_proxies.csv
# Output: reports/figures/E_tabla_e1_crisis_subsample.png
#         reports/figures/E_tabla_e2_triple_confounders.png
#         reports/figures/E_oster_triple.png
#         reports/figures/E_tabla_e4_herding_subsample.png
#         reports/figures/E_tabla_e5_herding_triple.png
#         reports/figures/E_oster_herding_triple.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")


# ── 0. Datos ──────────────────────────────────────────────────────────────────

panel <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                  show_col_types = FALSE) %>%
  arrange(iso3c, year, quarter) %>%
  mutate(
    Y   = portfolio_equity_usd_q / 1e9,
    r_t = -r_t_hf,

    # Crisis regime — consistente con B y C
    crisis_d       = as.integer(vix > 30),

    # Proxies e interacciones — construidas DESPUÉS de definir r_t y crisis_d
    inter_speed    = r_t * A_speed_lag1,
    A_speed_crisis = A_speed_lag1 * crisis_d,
    r_crisis       = r_t * crisis_d,
    tri_speed      = r_t * A_speed_lag1 * crisis_d,   # ← coef. de interés (E2)

    # Confounders interactuados con r_t (para E1)
    i_vix    = r_t * vix,
    i_carry  = r_t * real_interest_rate,
    i_spread = r_t * spread,
    i_fund   = r_t * fundamental_index,

    # Confounders × crisis_d (términos de orden medio para E2)
    vix_crisis   = vix * crisis_d,
    carry_crisis = real_interest_rate * crisis_d,
    sprd_crisis  = spread * crisis_d,
    fund_crisis  = fundamental_index * crisis_d,

    # Triples competidoras — r_t × confounder × crisis_d (términos de interés en E2/E5)
    tri_vix   = r_t * vix * crisis_d,
    tri_carry = r_t * real_interest_rate * crisis_d,
    tri_sprd  = r_t * spread * crisis_d,
    tri_fund  = r_t * fundamental_index * crisis_d,

    # A_herding — interacciones para E4–E6
    inter_herding    = r_t * A_herding_lag1,
    A_herding_crisis = A_herding_lag1 * crisis_d,
    tri_herding      = r_t * A_herding_lag1 * crisis_d
  ) %>%
  filter(country_group == "EME", !is.na(Y), !is.na(r_t))

# Submuestras por proxy (feols descarta NAs internamente; los panel_* fijan
# la muestra explícitamente para que etable/modelsummary muestren Obs correctas)
panel_s <- panel %>% filter(!is.na(A_speed_lag1))    # muestra A_speed
panel_h <- panel %>% filter(!is.na(A_herding_lag1))  # muestra A_herding

message("Obs EME total: ", nrow(panel))
message("  con A_speed_lag1:   ", nrow(panel_s),
        "  | crisis: ", sum(panel_s$crisis_d))
message("  con A_herding_lag1: ", nrow(panel_h),
        "  | crisis: ", sum(panel_h$crisis_d))


# ═══════════════════════════════════════════════════════════════════════════════
# E1 — SUBSAMPLE DE CRISIS: replica D1a restringido a VIX > 30
# ═══════════════════════════════════════════════════════════════════════════════
# Enfoque directo: dentro de crisis, ¿sobrevive r_t × A_speed a confounders?
# Ventaja: no requiere triples competidoras; el régimen ya está fijado.
# Coeficiente de interés: inter_speed (γ) — debe ser NEGATIVO (amplificación).
#
# Criterio: γ negativo y significativo, estable a lo ancho → la amplificación
# durante crisis es específica de A_speed y no del GFC/carry/spread.
# ───────────────────────────────────────────────────────────────────────────────

panel_crisis <- panel_s %>% filter(crisis_d == 1)
message("\nE1 — obs en crisis (speed): ", nrow(panel_crisis))

e1_base  <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                  | iso3c, data = panel_crisis, cluster = ~iso3c)

e1_vix   <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                     + vix + i_vix
                  | iso3c, data = panel_crisis, cluster = ~iso3c)

e1_carry <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                     + real_interest_rate + i_carry
                  | iso3c, data = panel_crisis, cluster = ~iso3c)

e1_risk  <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                     + spread + i_spread
                  | iso3c, data = panel_crisis, cluster = ~iso3c)

e1_fund  <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                     + fundamental_index + i_fund
                  | iso3c, data = panel_crisis, cluster = ~iso3c)

e1_full  <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                     + vix + i_vix
                     + real_interest_rate + i_carry
                     + spread + i_spread
                     + fundamental_index + i_fund
                  | iso3c, data = panel_crisis, cluster = ~iso3c)

message("\n=== E1 — Crisis subsample: evolución de γ ===")
etable(e1_base, e1_vix, e1_carry, e1_risk, e1_fund, e1_full,
       keep = "inter_speed", tex = FALSE)

tab_e1 <- modelsummary(
  list(
    "Crisis-base"   = e1_base,
    "+GFC (VIX)"    = e1_vix,
    "+Carry"        = e1_carry,
    "+Risk-off"     = e1_risk,
    "+Fundamentals" = e1_fund,
    "Saturado"      = e1_full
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
    title    = "E1 — Confounding en crisis: r_t × A_speed, submuestra VIX > 30",
    subtitle = "γ negativo = amplificación algorítmica en crisis. Debe ser estable y negativo a lo ancho."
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
    "SE clusterizados a nivel país. FE de país. Submuestra: VIX > 30 (períodos de estrés).
     Crisis definida consistentemente con B_gmm_table.R y C_kiviet_lsdvc.R.
     γ negativo y significativo → amplificación algorítmica real en crisis.
     γ negativo pero inestable a lo ancho → confounding por algún canal."
  )

gtsave(tab_e1, here("reports", "figures", "E_tabla_e1_crisis_subsample.png"))
message("Guardada: E_tabla_e1_crisis_subsample.png")


# ── E1b: subsample NORMAL (VIX ≤ 30) como espejo ─────────────────────────────
# Verifica que en períodos normales γ sea positivo (price discovery).
# El sign flip entre E1 y E1b es la evidencia central del régimen.

panel_normal <- panel_s %>% filter(crisis_d == 0)
message("E1b — obs en período normal (speed): ", nrow(panel_normal))

e1b_base <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                  | iso3c, data = panel_normal, cluster = ~iso3c)
e1b_full <- feols(Y ~ r_t + A_speed_lag1 + inter_speed
                     + vix + i_vix + real_interest_rate + i_carry
                     + spread + i_spread + fundamental_index + i_fund
                  | iso3c, data = panel_normal, cluster = ~iso3c)

message("\n=== E1b — Período normal: γ debe ser POSITIVO ===")
etable(e1b_base, e1b_full,
       keep = "inter_speed", tex = FALSE)


# ═══════════════════════════════════════════════════════════════════════════════
# E2 — MODELO COMPLETO CON TRIPLES COMPETIDORAS
# ═══════════════════════════════════════════════════════════════════════════════
# Benchmark: modelo FE-Triple de B_gmm_table.R (sin Y_lag — Contract §3.2).
# Para cada confounder se agrega la jerarquía completa de interacciones:
#   (1) confounder (nivel)
#   (2) confounder × crisis_d (permite al confounder variar entre regímenes)
#   (3) r_t × confounder (doble con el shock)
#   (4) r_t × confounder × crisis_d ← triple competidora
#
# Si tri_speed sobrevive la triple del VIX, la amplificación algorítmica en
# crisis no es el GFC condicionado al régimen — la amenaza más fuerte.
# ───────────────────────────────────────────────────────────────────────────────

# Base triple — FE-Triple de referencia (sin confounders)
e2_base <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed
  | iso3c, data = panel_s, cluster = ~iso3c
)

# + VIX (jerarquía completa)
e2_vix  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
    vix + vix_crisis + i_vix + tri_vix
  | iso3c, data = panel_s, cluster = ~iso3c
)

# + Carry
e2_carry <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
    real_interest_rate + carry_crisis + i_carry + tri_carry
  | iso3c, data = panel_s, cluster = ~iso3c
)

# + Risk-off
e2_risk  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
    spread + sprd_crisis + i_spread + tri_sprd
  | iso3c, data = panel_s, cluster = ~iso3c
)

# + Fundamentals
e2_fund  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
    fundamental_index + fund_crisis + i_fund + tri_fund
  | iso3c, data = panel_s, cluster = ~iso3c
)

# Saturado: todas las triples competidoras a la vez
e2_full  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
    vix + vix_crisis + i_vix + tri_vix +
    real_interest_rate + carry_crisis + i_carry + tri_carry +
    spread + sprd_crisis + i_spread + tri_sprd +
    fundamental_index + fund_crisis + i_fund + tri_fund
  | iso3c, data = panel_s, cluster = ~iso3c
)

message("\n=== E2 — Triple interaction: evolución de γ ===")
etable(e2_base, e2_vix, e2_carry, e2_risk, e2_fund, e2_full,
       keep = c("tri_speed", "inter_speed"), tex = FALSE)

tab_e2 <- modelsummary(
  list(
    "Triple-base" = e2_base,
    "+GFC trip."  = e2_vix,
    "+Carry trip."= e2_carry,
    "+Risk trip."  = e2_risk,
    "+Fund trip." = e2_fund,
    "Saturado"    = e2_full
  ),
  coef_map = c(
    "tri_speed"          = "γ: r_t × A_speed × Crisis ← INTERÉS",
    "inter_speed"        = "r_t × A_speed (régimen normal)",
    "r_crisis"           = "r_t × Crisis",
    "r_t"                = "r_t",
    "tri_vix"            = "r_t × VIX × Crisis",
    "tri_carry"          = "r_t × Carry × Crisis",
    "tri_sprd"           = "r_t × Spread × Crisis",
    "tri_fund"           = "r_t × Fund × Crisis"
  ),
  stars   = c("*" = .1, "**" = .05, "***" = .01),
  gof_map = c("nobs", "r.squared"),
  output  = "gt"
) %>%
  tab_header(
    title    = "E2 — Confounding de la triple interacción r_t × A_speed × Crisis",
    subtitle = "γ = amplificación algorítmica diferencial en crisis. Triples competidoras = GFC/carry/risk-off también condicionados al régimen."
  ) %>%
  tab_style(
    style     = cell_fill(color = "#eef4fb"),
    locations = cells_body(rows = 1)
  ) %>%
  tab_style(
    style     = cell_fill(color = "#f9f9f9"),
    locations = cells_body(rows = 2)
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  cols_width(everything() ~ px(110)) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país. Crisis = VIX > 30.
     Cada confounder entra con jerarquía completa: nivel, × Crisis, r_t × conf.,
     r_t × conf. × Crisis. El sign flip (inter_speed > 0, tri_speed < 0) debe
     mantenerse a lo ancho para validar la narrativa de amplificación en crisis."
  )

gtsave(tab_e2, here("reports", "figures", "E_tabla_e2_triple_confounders.png"))
message("Guardada: E_tabla_e2_triple_confounders.png")


# ═══════════════════════════════════════════════════════════════════════════════
# E3 — OSTER BOUNDS PARA LA TRIPLE INTERACCIÓN
# ═══════════════════════════════════════════════════════════════════════════════
# Misma lógica que D3, pero el coeficiente de interés es tri_speed.
# Modelo restringido: e2_base (sin confounders).
# Modelo controlado: e2_full (con cuatro triples competidoras).
# Misma muestra en ambos modelos (obs completas en todos los confounders).
# ───────────────────────────────────────────────────────────────────────────────

panel_oster_e <- panel_s %>%
  filter(!is.na(vix), !is.na(real_interest_rate),
         !is.na(spread), !is.na(fundamental_index))

message("\nE3 — Obs en muestra Oster (speed): ", nrow(panel_oster_e))

e3_dot  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed
  | iso3c, data = panel_oster_e, cluster = ~iso3c
)

e3_full <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
    vix + vix_crisis + i_vix + tri_vix +
    real_interest_rate + carry_crisis + i_carry + tri_carry +
    spread + sprd_crisis + i_spread + tri_sprd +
    fundamental_index + fund_crisis + i_fund + tri_fund
  | iso3c, data = panel_oster_e, cluster = ~iso3c
)

oster_delta_e <- function(m_dot, m_full, coef_name, Rmax_mult = 1.3, label) {
  beta_dot   <- coef(m_dot)[coef_name]
  beta_tilde <- coef(m_full)[coef_name]
  r2_dot     <- r2(m_dot,  "r2")
  r2_tilde   <- r2(m_full, "r2")
  r2_max     <- Rmax_mult * r2_tilde

  if (abs(beta_dot - beta_tilde) < 1e-10) {
    return(tibble(proxy = label, beta_dot = round(beta_dot, 4),
                  beta_tilde = round(beta_tilde, 4), r2_dot = round(r2_dot, 4),
                  r2_tilde = round(r2_tilde, 4), r2_max = round(r2_max, 4),
                  beta_star_d1 = round(beta_dot, 4),
                  delta_critico = Inf, diagnostico = "ROBUSTO (δ=Inf)"))
  }

  beta_star  <- beta_tilde -
    (beta_tilde - beta_dot) * (r2_max - r2_tilde) / (r2_tilde - r2_dot)
  delta_crit <- (beta_tilde * (r2_max - r2_tilde)) /
                ((beta_dot - beta_tilde) * (r2_tilde - r2_dot))

  diag <- case_when(
    abs(delta_crit) >= 1   ~ "ROBUSTO (δ≥1)",
    abs(delta_crit) >= 0.5 ~ "MODERADO (δ∈[.5,1))",
    TRUE                   ~ "FRÁGIL (δ<0.5)"
  )

  message(sprintf("\n=== Oster [%s] | β̈=%.4f β̃=%.4f | δ=%.4f → %s",
                  label, beta_dot, beta_tilde, delta_crit, diag))

  tibble(
    coeficiente   = label,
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

oster_tri   <- oster_delta_e(e3_dot, e3_full, "tri_speed",  label = "γ (triple: crisis)")
oster_inter <- oster_delta_e(e3_dot, e3_full, "inter_speed", label = "β₅ (normal)")

tab_oster_e <- bind_rows(oster_tri, oster_inter) %>%
  gt() %>%
  tab_header(
    title    = "E3 — Oster (2019): robustez de la triple interacción a no observables",
    subtitle = "δ crítico ≥ 1 → los no observables deben pesar MÁS que los observables para anular el coeficiente"
  ) %>%
  cols_label(
    coeficiente   = "Coeficiente",
    beta_dot      = "β̈ (sin controles)",
    beta_tilde    = "β̃ (con controles)",
    r2_dot        = "R̈²",
    r2_tilde      = "R̃²",
    r2_max        = "Rmax",
    beta_star_d1  = "β* bajo δ=1",
    delta_critico = "δ crítico",
    diagnostico   = "Diagnóstico"
  ) %>%
  tab_style(
    style = cell_fill(color = "#e8f5e9"),
    locations = cells_body(rows = str_detect(diagnostico, "ROBUSTO"))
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
    "Oster (2019) eq. 9. Modelo restringido: triple base (e2_base).
     Con controles: saturado e2_full (4 triples competidoras + jerarquías).
     Misma muestra en ambos modelos. R² within (feols). Rmax = 1.3×R̃²."
  )

gtsave(tab_oster_e, here("reports", "figures", "E_oster_triple.png"))
message("Guardada: E_oster_triple.png")


# ═══════════════════════════════════════════════════════════════════════════════
# E4 — SUBSAMPLE DE CRISIS: A_herding (espejo de E1)
# ═══════════════════════════════════════════════════════════════════════════════
# Coeficiente de interés: inter_herding — debe ser NEGATIVO en crisis.
# Benchmark: −9.510** (11_tabla_eme_vs_ae_triple.R, muestra completa).
# ───────────────────────────────────────────────────────────────────────────────

panel_crisis_h <- panel_h %>% filter(crisis_d == 1)
message("\nE4 — obs en crisis (herding): ", nrow(panel_crisis_h))

e4_base  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                  | iso3c, data = panel_crisis_h, cluster = ~iso3c)

e4_vix   <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                     + vix + i_vix
                  | iso3c, data = panel_crisis_h, cluster = ~iso3c)

e4_carry <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                     + real_interest_rate + i_carry
                  | iso3c, data = panel_crisis_h, cluster = ~iso3c)

e4_risk  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                     + spread + i_spread
                  | iso3c, data = panel_crisis_h, cluster = ~iso3c)

e4_fund  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                     + fundamental_index + i_fund
                  | iso3c, data = panel_crisis_h, cluster = ~iso3c)

e4_full  <- feols(Y ~ r_t + A_herding_lag1 + inter_herding
                     + vix + i_vix
                     + real_interest_rate + i_carry
                     + spread + i_spread
                     + fundamental_index + i_fund
                  | iso3c, data = panel_crisis_h, cluster = ~iso3c)

message("\n=== E4 — Crisis subsample (herding): evolución de γ ===")
etable(e4_base, e4_vix, e4_carry, e4_risk, e4_fund, e4_full,
       keep = "inter_herding", tex = FALSE)

tab_e4 <- modelsummary(
  list(
    "Crisis-base"   = e4_base,
    "+GFC (VIX)"    = e4_vix,
    "+Carry"        = e4_carry,
    "+Risk-off"     = e4_risk,
    "+Fundamentals" = e4_fund,
    "Saturado"      = e4_full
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
    title    = "E4 — Confounding en crisis: r_t × A_herding, submuestra VIX > 30",
    subtitle = "γ negativo = amplificación algorítmica en crisis. Benchmark full-sample: −9.510** (11_eme_vs_ae)."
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
    "SE clusterizados a nivel país. FE de país. Submuestra: VIX > 30.
     A_herding: correlación rolling 8Q entre Δ% país y benchmark global BIS.
     γ negativo y estable a lo ancho → amplificación de herding en crisis
     no es GFC/carry/spread disfrazado."
  )

gtsave(tab_e4, here("reports", "figures", "E_tabla_e4_herding_subsample.png"))
message("Guardada: E_tabla_e4_herding_subsample.png")


# ═══════════════════════════════════════════════════════════════════════════════
# E5 — MODELO COMPLETO CON TRIPLES COMPETIDORAS: A_herding (espejo de E2)
# ═══════════════════════════════════════════════════════════════════════════════
# Coeficiente de interés: tri_herding = r_t × A_herding × Crisis_t
# Test crítico: ¿sobrevive −9.510** cuando los confounders también pueden
# amplificarse diferencialmente en crisis (r_t × confounder × crisis)?
# ───────────────────────────────────────────────────────────────────────────────

e5_base <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding
  | iso3c, data = panel_h, cluster = ~iso3c
)

e5_vix  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding +
    vix + vix_crisis + i_vix + tri_vix
  | iso3c, data = panel_h, cluster = ~iso3c
)

e5_carry <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding +
    real_interest_rate + carry_crisis + i_carry + tri_carry
  | iso3c, data = panel_h, cluster = ~iso3c
)

e5_risk  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding +
    spread + sprd_crisis + i_spread + tri_sprd
  | iso3c, data = panel_h, cluster = ~iso3c
)

e5_fund  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding +
    fundamental_index + fund_crisis + i_fund + tri_fund
  | iso3c, data = panel_h, cluster = ~iso3c
)

e5_full  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding +
    vix + vix_crisis + i_vix + tri_vix +
    real_interest_rate + carry_crisis + i_carry + tri_carry +
    spread + sprd_crisis + i_spread + tri_sprd +
    fundamental_index + fund_crisis + i_fund + tri_fund
  | iso3c, data = panel_h, cluster = ~iso3c
)

message("\n=== E5 — Triple herding: evolución de γ ===")
etable(e5_base, e5_vix, e5_carry, e5_risk, e5_fund, e5_full,
       keep = c("tri_herding", "inter_herding"), tex = FALSE)

tab_e5 <- modelsummary(
  list(
    "Triple-base"  = e5_base,
    "+GFC trip."   = e5_vix,
    "+Carry trip." = e5_carry,
    "+Risk trip."  = e5_risk,
    "+Fund trip."  = e5_fund,
    "Saturado"     = e5_full
  ),
  coef_map = c(
    "tri_herding"        = "γ: r_t × A_herding × Crisis ← INTERÉS",
    "inter_herding"      = "r_t × A_herding (régimen normal)",
    "r_crisis"           = "r_t × Crisis",
    "r_t"                = "r_t",
    "tri_vix"            = "r_t × VIX × Crisis",
    "tri_carry"          = "r_t × Carry × Crisis",
    "tri_sprd"           = "r_t × Spread × Crisis",
    "tri_fund"           = "r_t × Fund × Crisis"
  ),
  stars   = c("*" = .1, "**" = .05, "***" = .01),
  gof_map = c("nobs", "r.squared"),
  output  = "gt"
) %>%
  tab_header(
    title    = "E5 — Confounding de la triple interacción r_t × A_herding × Crisis",
    subtitle = "γ = −9.510** (base). ¿Sobrevive cuando GFC/carry/risk-off/fundamentals también pueden amplificarse en crisis?"
  ) %>%
  tab_style(
    style     = cell_fill(color = "#fef9e7"),
    locations = cells_body(rows = 1)
  ) %>%
  tab_style(
    style     = cell_fill(color = "#f9f9f9"),
    locations = cells_body(rows = 2)
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  cols_width(everything() ~ px(110)) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país. Crisis = VIX > 30.
     Cada confounder entra con jerarquía completa: nivel, × Crisis, r_t × conf.,
     r_t × conf. × Crisis. γ negativo y estable → confounding por esos canales descartado.
     Test prioritario: ¿sobrevive r_t × A_herding × Crisis a r_t × VIX × Crisis?"
  )

gtsave(tab_e5, here("reports", "figures", "E_tabla_e5_herding_triple.png"))
message("Guardada: E_tabla_e5_herding_triple.png")


# ═══════════════════════════════════════════════════════════════════════════════
# E6 — OSTER BOUNDS PARA LA TRIPLE INTERACCIÓN DE A_herding (espejo de E3)
# ═══════════════════════════════════════════════════════════════════════════════
# Modelo restringido: e5_base.
# Modelo controlado: e5_full (cuatro triples competidoras + jerarquías).
# Misma muestra en ambos (obs completas en todos los confounders).
# ───────────────────────────────────────────────────────────────────────────────

panel_oster_h <- panel_h %>%
  filter(!is.na(vix), !is.na(real_interest_rate),
         !is.na(spread), !is.na(fundamental_index))

message("\nE6 — Obs en muestra Oster (herding): ", nrow(panel_oster_h))

e6_dot  <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding
  | iso3c, data = panel_oster_h, cluster = ~iso3c
)

e6_full <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding +
    vix + vix_crisis + i_vix + tri_vix +
    real_interest_rate + carry_crisis + i_carry + tri_carry +
    spread + sprd_crisis + i_spread + tri_sprd +
    fundamental_index + fund_crisis + i_fund + tri_fund
  | iso3c, data = panel_oster_h, cluster = ~iso3c
)

oster_tri_h   <- oster_delta_e(e6_dot, e6_full, "tri_herding",
                               label = "γ (triple herding: crisis)")
oster_inter_h <- oster_delta_e(e6_dot, e6_full, "inter_herding",
                               label = "β₅ herding (normal)")

tab_oster_h <- bind_rows(oster_tri_h, oster_inter_h) %>%
  gt() %>%
  tab_header(
    title    = "E6 — Oster (2019): robustez de r_t × A_herding × Crisis a no observables",
    subtitle = "δ crítico ≥ 1 → los no observables deben pesar MÁS que los observables para anular γ"
  ) %>%
  cols_label(
    coeficiente   = "Coeficiente",
    beta_dot      = "β̈ (sin controles)",
    beta_tilde    = "β̃ (con controles)",
    r2_dot        = "R̈²",
    r2_tilde      = "R̃²",
    r2_max        = "Rmax",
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
    "Oster (2019) eq. 9. Modelo restringido: e5_base (triple herding sin confounders).
     Con controles: e5_full (4 triples competidoras + jerarquías). Misma muestra.
     R² within (feols). Rmax = 1.3×R̃². Coeficiente de interés: tri_herding."
  )

gtsave(tab_oster_h, here("reports", "figures", "E_oster_herding_triple.png"))
message("Guardada: E_oster_herding_triple.png")


message("\n=== RESUMEN E_triple_confounding.R ===")
message("── A_speed (referencia) ──────────────────────────")
message("E1  — Crisis subsample:         E_tabla_e1_crisis_subsample.png")
message("E1b — Normal (espejo):          consola")
message("E2  — Triples competidoras:     E_tabla_e2_triple_confounders.png")
message("E3  — Oster triple speed:       E_oster_triple.png")
message("── A_herding (resultado central) ─────────────────")
message("E4  — Crisis subsample herding: E_tabla_e4_herding_subsample.png")
message("E5  — Triples competidoras:     E_tabla_e5_herding_triple.png")
message("E6  — Oster triple herding:     E_oster_herding_triple.png")
message("\nE_triple_confounding.R completado.")
