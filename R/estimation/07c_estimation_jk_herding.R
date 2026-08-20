# =============================================================================
# 07c_estimation_jk_herding.R
# Descomposición Jarociński-Karadi (MP puro vs. CBI) para A_herding.
#
# Extensión de 07b_estimation_jk.R y 08_triple_interaccion.R — NO modifica
# scripts existentes (regla de inmutabilidad del pipeline).
#
# QUÉ CIERRA ESTE SCRIPT
# ----------------------
# 07b corrió la descomposición JK únicamente para A_speed (interacción simple,
# sin régimen de crisis). El resultado central del paper (08, tabla MT2) es la
# TRIPLE interacción r_t × A_herding × Crisis_t = -9.581**. La pregunta abierta
# que señala el paper integrado v2 es si esa amplificación específica de crisis
# carga sobre el componente MP puro o el componente CBI del shock. Este script
# responde eso: reestima la triple interacción saturada de 08, reemplazando
# r_t por cada serie jk_* (pm y mediana, MP y CBI), para A_herding.
#
# CONVENCIÓN DE SIGNO (heredada de 07b, verificada ahí con 2020Q1):
#   r_t = -r_t_hf            -> positivo = expansivo
#   jk_* NO se niegan de nuevo: la fuente ya es negativo=expansivo, y 07b
#   verificó que negando una vez (jk_* = -jk_*_original) se iguala la
#   convención de r_t. Repetimos exactamente esa transformación acá.
#
# Input:  data/processed/panel_master_proxies.csv   (RAP, ya usado por 07b/08)
# Output: reports/figures/07c_tabla_jk_herding_triple.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

panel <- read_csv(here("data", "processed", "panel_master_proxies.csv"),
                   show_col_types = FALSE) %>%
  filter(country_group == "EME") %>%
  mutate(
    Y        = portfolio_equity_usd_q / 1e9,
    r_t      = -r_t_hf,
    jk_MP_pm   = -jk_MP_pm,
    jk_CBI_pm  = -jk_CBI_pm,
    jk_MP_med  = -jk_MP_med,
    jk_CBI_med = -jk_CBI_med,
    crisis_d = as.integer(vix > 30)
  )

cat("Chequeo signo JK 2020Q1 — valida el componente MP puro (Fed cut inequívoco):\n")
panel %>%
  distinct(year, quarter, jk_MP_pm, jk_MP_med, jk_CBI_pm, jk_CBI_med) %>%
  filter(year == 2020, quarter == 1) %>%
  print()
cat("Nota: jk_CBI_pm en 2020Q1 ~ 0 (componente CBI ≈ nulo ese trimestre);\n",
    "2020Q1 no valida el signo de CBI, solo el de MP. jk_CBI_pm tiene ~40%\n",
    "de ceros exactos en la muestra de estimación (trimestres sin dato JK,\n",
    "rellenados con 0 en 02b_merge_panel_extended.R, no son NA) -> su columna\n",
    "queda débilmente identificada; las series _med (sin ceros) son la\n",
    "comparación MP-vs-CBI más confiable.\n")

# ── Triple interacción saturada, un shock a la vez ────────────────────────────
# Misma estructura que 08_triple_interaccion.R (MT2), reemplazando r_t.

estimar_triple <- function(shock_var, data) {
  d <- data %>%
    mutate(
      shock          = .data[[shock_var]],
      shock_crisis   = shock * crisis_d,
      herding_crisis = A_herding_lag1 * crisis_d,
      shock_herding  = shock * A_herding_lag1,
      tri            = shock * A_herding_lag1 * crisis_d
    ) %>%
    # Trimestres sin dato JK vienen rellenados con 0 desde
    # 02b_merge_panel_extended.R (sum(na.rm=TRUE)), no como NA — igual
    # tratamiento que r_t_hf. El filter no elimina esos casos (correcto:
    # "sin sorpresa ese trimestre" = shock 0, no observación faltante).
    filter(!is.na(shock), !is.na(A_herding_lag1))

  feols(
    Y ~ shock + A_herding_lag1 + crisis_d +
      shock_crisis + herding_crisis + shock_herding + tri | iso3c,
    data    = d,
    cluster = ~iso3c
  )
}

m_rt      <- estimar_triple("r_t",       panel)   # benchmark (= MT2 de 08)
m_MP_pm   <- estimar_triple("jk_MP_pm",  panel)
m_CBI_pm  <- estimar_triple("jk_CBI_pm", panel)
m_MP_med  <- estimar_triple("jk_MP_med", panel)
m_CBI_med <- estimar_triple("jk_CBI_med",panel)

cat("\n=== N por modelo ===\n")
for (nm in c("m_rt","m_MP_pm","m_CBI_pm","m_MP_med","m_CBI_med")) {
  mod <- get(nm)
  cat(nm, ": N =", mod$nobs, "\n")
}

etable(
  m_rt, m_MP_pm, m_CBI_pm, m_MP_med, m_CBI_med,
  headers = c("r_t_hf\n(USMPD, MT2)", "JK MP\n(sign restr.)",
              "JK CBI\n(sign restr.)", "JK MP\n(mediana)", "JK CBI\n(mediana)"),
  keep_raw = "tri",
  dict = c(tri = "Shock x A_herding x Crisis"),
  fitstat = c("n", "r2")
)

modelsummary(
  list(
    "r_t_hf (USMPD, MT2)"  = m_rt,
    "JK MP (sign restr.)"  = m_MP_pm,
    "JK CBI (sign restr.)" = m_CBI_pm,
    "JK MP (mediana)"      = m_MP_med,
    "JK CBI (mediana)"     = m_CBI_med
  ),
  coef_map = c(
    "tri" = "Shock x A_herding x Crisis"
  ),
  stars   = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map = c("nobs", "r.squared"),
  output  = "gt"
) %>%
  tab_header(
    title    = "Descomposición JK del canal A_herding x Crisis",
    subtitle = "Triple interacción saturada (misma especificación que MT2 de 08)"
  ) %>%
  tab_source_note("SE clusterizados a nivel país (N=19 clusters). FE de país en
                   todos los modelos. Muestra EME. Positivo = expansivo para r_t
                   y el componente MP; para CBI la negación solo iguala unidades
                   con MP, no implica 'expansivo'. jk_CBI_pm tiene ~40% de ceros
                   exactos en la muestra -> lectura de esa columna con cautela.") %>%
  gtsave(here("reports", "figures", "07c_tabla_jk_herding_triple.png"))

message("Guardada: reports/figures/07c_tabla_jk_herding_triple.png")
