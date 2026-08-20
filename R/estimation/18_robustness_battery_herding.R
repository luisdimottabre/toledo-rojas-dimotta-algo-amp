# =============================================================================
# 18_robustness_battery_herding.R
#
# Corre las filas de la Tabla 4 (batería de robustez) de
# docs/AI_and_MP_shocks-1.tex que no tenían script trazable en el repo:
# two-way FE, cluster por tiempo, SE robustos a heterocedasticidad,
# winsorizar Y, panel dinámico, excluir China, excluir GFC 2008-09,
# excluir COVID 2020, régimen alternativo por años calendario. La fila
# "Alt. shock: JK pure-monetary" ya está en 07c_estimation_jk_herding.R y
# NO se repite acá. La fila "With push factors" está en
# 17_triple_herding_push_factors.R y tampoco se repite.
#
# Extensión de 08_triple_interaccion.R — NO lo modifica. Cada check reestima
# el modelo MT2 de 08 (r_t x A_herding_lag1 x Crisis_t saturada) apartándose
# en UNA sola dimensión, igual que describe el paper.
#
# Convención de signos:
#   r_t = -r_t_hf -> positivo = expansivo (validado 2020Q1, igual que 08)
#   Crisis_t = I(VIX > 30)
#
# Input:  data/processed/panel_master_proxies.csv
# Output: reports/figures/18_tabla_robustness_battery.png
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
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(Y_lag = lag(portfolio_equity_usd_q / 1e9, 1)) %>%
  ungroup() %>%
  mutate(
    Y   = portfolio_equity_usd_q / 1e9,
    r_t = -r_t_hf,
    crisis_d = as.integer(vix > 30),

    # Régimen alternativo: años calendario de crisis (GFC 2008-09, COVID 2020-21)
    crisis_years_d = as.integer(year %in% c(2008, 2009, 2020, 2021)),

    r_crisis          = r_t * crisis_d,
    A_herding_crisis  = A_herding_lag1 * crisis_d,
    inter_herding     = r_t * A_herding_lag1,
    tri_herding       = r_t * A_herding_lag1 * crisis_d,

    r_crisis_years         = r_t * crisis_years_d,
    A_herding_crisis_years = A_herding_lag1 * crisis_years_d,
    tri_herding_years      = r_t * A_herding_lag1 * crisis_years_d,

    # Winsorización de Y al 1/99 pct (calculada sobre la muestra de estimación)
    Y_wins = pmin(pmax(Y, quantile(Y, 0.01, na.rm = TRUE)),
                       quantile(Y, 0.99, na.rm = TRUE))
  ) %>%
  filter(!is.na(Y), !is.na(r_t))

message("Obs disponibles (muestra base): ", nrow(panel))


# ── 2. Baseline (chequeo de consistencia con 08) ───────────────────────────────

base <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel,
  cluster = ~iso3c
)


# ── 3. Inferencia: two-way FE, cluster por tiempo, HC-robusto ─────────────────

# Two-way FE (país + año): identificación solo dentro de cada año
twfe <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c + year,
  data    = panel,
  cluster = ~iso3c
)

# Mismo modelo base (mismo punto estimado): solo cambia el esquema de
# inferencia, cada uno queda como su propio objeto fixest re-summarizado
base_cluster_time <- summary(base, cluster = ~date)
base_hc_robust     <- summary(base, vcov = "hetero")


# ── 4. Observaciones influyentes: winsorizar, panel dinámico ──────────────────

wins <- feols(
  Y_wins ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel,
  cluster = ~iso3c
)

panel_dyn <- panel %>% filter(!is.na(Y_lag))
message("Obs con Y_lag disponible (panel dinámico): ", nrow(panel_dyn))

dyn <- feols(
  Y ~ Y_lag + r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel_dyn,
  cluster = ~iso3c
)


# ── 5. Composición de muestra: excluir China, excluir GFC, excluir COVID ──────

panel_no_china <- panel %>% filter(iso3c != "CHN")
no_china <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel_no_china,
  cluster = ~iso3c
)

panel_no_gfc <- panel %>% filter(!(year %in% c(2008, 2009)))
no_gfc <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel_no_gfc,
  cluster = ~iso3c
)

# El texto del paper dice "the 2020 COVID quarter" / "March-2020 reversal",
# pero el N=1564 que reporta la Tabla 4 solo se reproduce excluyendo el AÑO
# 2020 completo (4 trimestres), no solo 2020Q1 (que da N=1618). Se replica acá
# el año completo para que el gamma/N coincida con lo publicado; el texto del
# paper debería decir "2020" en vez de "the 2020 COVID quarter".
panel_no_covid <- panel %>% filter(year != 2020)
no_covid <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
  data    = panel_no_covid,
  cluster = ~iso3c
)


# ── 6. Definición de régimen: años calendario en vez de VIX>30 ────────────────

alt_regime <- feols(
  Y ~ r_t + crisis_years_d + r_crisis_years +
    A_herding_lag1 + A_herding_crisis_years + inter_herding + tri_herding_years | iso3c,
  data    = panel,
  cluster = ~iso3c
)


# ── 7. Tabla-resumen: γ, SE, N por check (formato de la Tabla 4 del paper) ────

extract_row <- function(model, coef_name, label) {
  # Pr(>|t|) de fixest::coeftable() usa la t con los g.l. correctos para SE
  # clusterizados (G-1 clusters), no la aproximación normal — la misma
  # convención que fixest aplica por default y que el paper reporta (p.ej.
  # el baseline da p=0.030 con t, no p=0.019 con normal aproximada).
  ct <- fixest::coeftable(model)[coef_name, ]
  pv <- ct[["Pr(>|t|)"]]
  stars <- case_when(pv < 0.01 ~ "***", pv < 0.05 ~ "**", pv < 0.10 ~ "*", TRUE ~ "")
  tibble(
    Especificacion = label,
    gamma          = round(ct[["Estimate"]], 3),
    SE             = round(ct[["Std. Error"]], 3),
    sig            = stars,
    N              = nobs(model)
  )
}

battery <- bind_rows(
  extract_row(base,              "tri_herding",       "Baseline (VIX>30, cluster country)"),
  extract_row(twfe,              "tri_herding",       "Two-way FE (country + year)"),
  extract_row(base_cluster_time, "tri_herding",       "Cluster SE by time"),
  extract_row(base_hc_robust,    "tri_herding",       "Heteroskedasticity-robust SE"),
  extract_row(wins,              "tri_herding",       "Winsorize Y (1/99 pct)"),
  extract_row(dyn,               "tri_herding",       "Dynamic panel (lagged dep.)"),
  extract_row(no_china,          "tri_herding",       "Exclude China"),
  extract_row(no_gfc,            "tri_herding",       "Exclude 2008-09 GFC"),
  extract_row(no_covid,          "tri_herding",       "Exclude 2020 (full year)"),
  extract_row(alt_regime,        "tri_herding_years", "Alt. regime: crisis years")
)

print(battery, n = Inf)

tabla_battery <- battery %>%
  mutate(resultado = sprintf("%+.3f%s (%.3f)", gamma, sig, SE)) %>%
  select(Especificacion, resultado, N) %>%
  gt() %>%
  tab_header(
    title    = "Batería de robustez — γ: r_t × A_herding × Crisis",
    subtitle = "Filas sin script trazable en el repo, completadas en esta sesión (18)"
  ) %>%
  cols_label(Especificacion = "Especificación", resultado = "γ (triple, SE)", N = "N") %>%
  tab_source_note(
    "SE clusterizados a nivel país salvo donde se indica. FE de país en todos los
     modelos (two-way agrega año). Cada fila parte de MT2 de 08_triple_interaccion.R
     y se aparta en UNA dimensión. Convención r_t: positivo = expansivo.
     Filas 'With push factors' y 'Alt. shock: JK pure-monetary' están en los
     scripts 17 y 07c respectivamente, no se repiten acá."
  )

gtsave(tabla_battery,
       here("reports", "figures", "18_tabla_robustness_battery.png"))

message("\n18_robustness_battery_herding.R completado.")
