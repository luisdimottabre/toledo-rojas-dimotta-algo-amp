# =============================================================================
# 05_panel_estimation.R
# Estimación del modelo de panel con interacción algorítmica
#
# Modelo base: Y_{it} = a*r_t + b*A_{it-1} + c*(r_t * A_{it-1}) + mu_i + lambda_t + e_{it}
#
# Y_{it}  = portfolio_equity_usd (flujos de portafolio de equity)
# r_t     = mp_shock (sorpresa de política monetaria EE.UU.)
# A_{it}  = A_speed_lag1 y A_herding_lag1 (proxies algorítmicas rezagadas)
# c       = coeficiente de amplificación (hipótesis principal)
#
# Input:  data/processed/panel_master_proxies.csv
# Output: data/processed/estimation_results.csv
#         reports/figures/ (gráficos de efectos marginales)
# =============================================================================
  
library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")

clusters <- read_csv(here("data", "interim", "cluster_assignments.csv"),
                     show_col_types = FALSE) %>%
  select(iso3c, cluster_k4)

  # ── 1. Cargar y preparar ──────────────────────────────────────────────────────
  
panel <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                    show_col_types = FALSE) %>%
  mutate(
      # Índice de tiempo para efectos fijos de período
      period_id = as.integer(factor(paste0(year, "-Q", quarter))),
      # Y en miles de millones para coeficientes legibles
      Y = portfolio_equity_usd_q / 1e9,
      # NOTA: r_t_hf está en convención "negativo = expansivo, positivo = contractivo"
      # (2020Q1 = -0.474 refleja los recortes de emergencia de la Fed)
      # Se niega para que positivo = expansivo, consistente con la interpretación
      # económica estándar donde un shock positivo aumenta flujos hacia EMs
      r_t = -r_t_hf,
      # Interacciones
      inter_speed   = r_t * A_speed_lag1,
      inter_herding = r_t * A_herding_lag1,
      inter_speed_net      = r_t * A_speed_net_lag1,    # nuevo
      inter_herding_net    = r_t * A_herding_net_lag1
    ) %>%
  filter(country_group == "EME", !is.na(Y), !is.na(r_t))

  
message("Obs disponibles para estimación: ", nrow(panel))
message("Países: ", n_distinct(panel$iso3c))
message("Obs con A_speed_lag1:   ", sum(!is.na(panel$A_speed_lag1)))
message("Obs con A_herding_lag1: ", sum(!is.na(panel$A_herding_lag1)))
  

panel <- panel %>%
  left_join(clusters, by = "iso3c") %>%
  mutate(cluster_f = as.factor(cluster_k4))

message("Clusters agregados a cada país: ", n_distinct(panel$cluster_k4))

  # ── 2. Estimación ─────────────────────────────────────────────────────────────
  
  # M1 — Baseline: solo shock monetario, FE país
m1 <- feols(
    Y ~ r_t | iso3c,
    data    = panel,
    cluster = ~iso3c
  )
  
  # M2 — A_speed: solo FE de país (r_t necesita variación temporal libre)
m2 <- feols(
    Y ~ r_t + A_speed_lag1 + inter_speed | iso3c,
    data    = panel,
    cluster = ~iso3c
  )
  
  # M3 — A_herding: solo FE de país
m3 <- feols(
    Y ~ r_t + A_herding_lag1 + inter_herding | iso3c,
    data    = panel,
    cluster = ~iso3c
  )
  
  # M4 — Ambas proxies
m4 <- feols(
    Y ~ r_t + A_speed_lag1 + A_herding_lag1 + 
      inter_speed + inter_herding | iso3c,
    data    = panel,
    cluster = ~iso3c
  )
  
  # M5 — Con controles macro
m5 <- feols(
    Y ~ r_t + A_speed_lag1 + inter_speed + 
      gdp_growth + ca_gdp | iso3c,
    data    = panel,
    cluster = ~iso3c
  )

m6 <- feols(
  Y ~ r_t + A_speed_net_lag1 + inter_speed_net | iso3c,
  data    = panel,
  cluster = ~iso3c
)

m7 <- feols(
  Y ~ r_t + A_herding_net_lag1 + inter_herding_net | iso3c,
  data    = panel,
  cluster = ~iso3c
)  

# M8 — A_speed con FE de cluster (absorbe heterogeneidad entre clusters)
#m8 <- feols(
#  Y ~ r_t + A_speed_lag1 + inter_speed | iso3c + cluster_f,
#  data    = panel,
#  cluster = ~iso3c
#)

# M9 — Interacción shock × cluster
# DESACTIVADO: cluster definido sobre 30 países (incluye AEs) → los centroides
# están influenciados por AEs, violando §1.2 del Contrato. El cluster es
# solo descriptivo (scatter); no entra como regresor.
#m9 <- feols(
#  Y ~ r_t + A_speed_lag1 + inter_speed + r_t:cluster_f | iso3c,
#  data    = panel,
#  cluster = ~iso3c
#)
# ── 3. Tabla de resultados ────────────────────────────────────────────────────
  
message("\n=== RESULTADOS DE ESTIMACIÓN ===")
  
etable(
    m1, m2, m3, m4, m5,
    dict = c(
      r_t             = "r_t_hf (sorpresa de alta frecuencia USMPD/FRBSF — Acosta et al. 2025)",
      A_speed_lag1    = "A_speed (t-1)",
      A_herding_lag1  = "A_herding (t-1)",
      inter_speed     = "r_t × A_speed (t-1)",
      inter_herding   = "r_t × A_herding (t-1)",
      gdp_growth      = "Crecimiento PBI",
      vix             = "VIX",
      ca_gdp          = "Cuenta corriente/PBI"
    ),
    fitstat  = c("n", "r2", "wr2"),
    tex      = FALSE
  )
  
  # Modelo con mp_shock original (benchmark)
m_old <- feols(
    Y ~ mp_shock + A_speed_lag1 + (mp_shock * A_speed_lag1) | iso3c,
    data    = panel,
    cluster = ~iso3c
  )
  
# Tabla comparativa
etable(m_old, m2,
         headers = c("mp_shock (fed funds change)", "r_t_hf (sorpresa HF)"),
         tex     = FALSE)
# ── 4. Efecto marginal condicional ────────────────────────────────────────────
# ∂Y/∂r_t = â + ĉ * A_{it-1}
# Graficamos sobre el rango de A para visualizar la amplificación

# Extraer coeficientes de M2 (A_speed)
coef_m2    <- coef(m2)
a_hat      <- coef_m2["r_t"]
c_hat      <- coef_m2["inter_speed"]
se_matrix  <- vcov(m2)

# Grid de valores de A_speed
A_grid <- seq(
  quantile(panel$A_speed_lag1, 0.05, na.rm = TRUE),
  quantile(panel$A_speed_lag1, 0.95, na.rm = TRUE),
  length.out = 100
)

# Efecto marginal y su error estándar
# Var(â + ĉ*A) = Var(â) + A²*Var(ĉ) + 2A*Cov(â,ĉ)
mfx_df <- tibble(A = A_grid) %>%
  mutate(
    mfx  = a_hat + c_hat * A,
    var_mfx = se_matrix["r_t", "r_t"] +
      A^2 * se_matrix["inter_speed", "inter_speed"] +
      2 * A * se_matrix["r_t", "inter_speed"],
    se_mfx  = sqrt(var_mfx),
    ci_low  = mfx - 1.645 * se_mfx,   # IC 90%
    ci_high = mfx + 1.645 * se_mfx
  )

# Gráfico efecto marginal — A_speed
p_mfx_speed <- ggplot(mfx_df, aes(x = A, y = mfx)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#2166ac", alpha = 0.15) +
  geom_line(color = "#2166ac", linewidth = 1.1) +
  annotate("text",
           x = quantile(A_grid, 0.05),
           y = max(mfx_df$ci_high) * 0.9,
           label = paste0("ĉ = ", round(c_hat, 3),
                          "\np-valor: ", round(pvalue(m2)["inter_speed"], 3)),
           hjust = 0, size = 3.5, color = "#2166ac") +
  labs(
    title    = "Efecto marginal del shock monetario sobre flujos de portafolio",
    subtitle = "∂Y/∂r_t = â + ĉ × A_speed_{i,t-1}  |  IC 90%  |  TWFE país + período",
    x        = "A_speed_{i,t-1} (percentiles 5–95)",
    y        = "Efecto marginal sobre portfolio_equity (USD bn)",
    caption  = "Errores estándar clusterizados a nivel país"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURES_DIR, "05_mfx_speed.png"),
       p_mfx_speed, width = 8, height = 5, dpi = 150)

message("Gráfico guardado: reports/figures/mfx_speed.png")

# Repetir para A_herding (M3)
coef_m3   <- coef(m3)
a_hat3    <- coef_m3["r_t"]
c_hat3    <- coef_m3["inter_herding"]
se_matrix3 <- vcov(m3)

A_grid3 <- seq(
  quantile(panel$A_herding_lag1, 0.05, na.rm = TRUE),
  quantile(panel$A_herding_lag1, 0.95, na.rm = TRUE),
  length.out = 100
)

mfx_df3 <- tibble(A = A_grid3) %>%
  mutate(
    mfx     = a_hat3 + c_hat3 * A,
    var_mfx = se_matrix3["r_t", "r_t"] +
      A^2 * se_matrix3["inter_herding", "inter_herding"] +
      2 * A * se_matrix3["r_t", "inter_herding"],
    se_mfx  = sqrt(var_mfx),
    ci_low  = mfx - 1.645 * se_mfx,
    ci_high = mfx + 1.645 * se_mfx
  )

p_mfx_herding <- ggplot(mfx_df3, aes(x = A, y = mfx)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = "#d6604d", alpha = 0.15) +
  geom_line(color = "#d6604d", linewidth = 1.1) +
  annotate("text",
           x = quantile(A_grid3, 0.05),
           y = max(mfx_df3$ci_high) * 0.9,
           label = paste0("ĉ = ", round(c_hat3, 3),
                          "\np-valor: ", round(pvalue(m3)["inter_herding"], 3)),
           hjust = 0, size = 3.5, color = "#d6604d") +
  labs(
    title    = "Efecto marginal del shock monetario sobre flujos de portafolio",
    subtitle = "∂Y/∂r_t = â + ĉ × A_herding_{i,t-1}  |  IC 90%  |  TWFE país + período",
    x        = "A_herding_{i,t-1} (percentiles 5–95)",
    y        = "Efecto marginal sobre portfolio_equity (USD bn)",
    caption  = "Errores estándar clusterizados a nivel país"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURES_DIR, "05_mfx_herding.png"),
       p_mfx_herding, width = 8, height = 5, dpi = 150)

message("Gráfico guardado: reports/figures/mfx_herding.png")

# ── 5. Placebo test ───────────────────────────────────────────────────────────

set.seed(42)
panel_placebo <- panel %>%
  mutate(
    A_placebo  = sample(A_speed_lag1, n(), replace = FALSE),
    inter_plac = r_t * A_placebo
  )

m_placebo <- feols(
  Y ~ r_t + A_placebo + inter_plac | iso3c,  # ← consistente con M2
  data    = panel_placebo,
  cluster = ~iso3c
)

message("\n=== PLACEBO TEST ===")
etable(m2, m_placebo,
       headers = c("M2 — Principal", "Placebo (A aleatorizada)"),
       tex     = FALSE)


# ── 6. Análisis por régimen (crisis vs normal) ────────────────────────────────
panel_crisis <- panel %>%
  mutate(crisis = vix > 30)

m_crisis <- feols(
  Y ~ r_t + A_speed_lag1 + inter_speed | iso3c,
  data    = filter(panel_crisis, crisis),
  cluster = ~iso3c
)

m_normal <- feols(
  Y ~ r_t + A_speed_lag1 + inter_speed | iso3c,
  data    = filter(panel_crisis, !crisis),
  cluster = ~iso3c
)

message("\n04_panel_estimation.R completado.")

etable(m_crisis, m_normal,
       headers = c("Períodos de crisis", "Períodos normales"),
       tex = FALSE)

# ── 6b. Tabla formal de regímenes ─────────────────────────────────────────────

tabla_regimenes <- modelsummary(
  list(
    "Crisis (VIX>30)"           = m_crisis,
    "Períodos normales"         = m_normal
  ),
  coef_rename = c(
    "r_t"          = "Shock MP (r_t_hf)",
    "A_speed_lag1" = "A_speed (t-1)",
    "inter_speed"  = "r_t × A_speed (t-1)"
  ),
  stars    = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map  = c("nobs", "r.squared"),
  output   = "gt"
) %>%
  tab_header(
    title    = "Heterogeneidad por régimen",
    subtitle = "Variable dependiente: Flujos de portafolio de equity (USD bn)"
  ) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país en todos los modelos.
     Crisis = VIX>30 (estrés financiero global). Positivo = expansivo en r_t."
  ) %>%
  tab_footnote(
    footnote = "La insignificancia full-sample refleja heterogeneidad de signo entre regímenes, 
                no ausencia de efecto. Ver Tabla 1 para especificación completa.",
    locations = cells_body(rows = 1)
  )

gtsave(tabla_regimenes,
       here("reports", "figures", "05_tabla_regimenes.png"))

message("Guardada: reports/figures/tabla_regimenes_v2.png")


# Tabla en formato gt (HTML/PDF friendly)
tabla <- modelsummary(
  list(
    "M1 — Baseline"       = m1,
    "M2 — A_speed"        = m2,
    "M3 — A_herding"      = m3,
    "M4 — Ambas"          = m4,
    "M5 — Controles"      = m5,
    "M6 — Speed neto"     = m6,
    "M7 — Herding neto"   = m7,
    #"M8 — FE cluster"     = m8,
    #"M9 — Shock×cluster"  = m9   # desactivado: ver comentario M9 arriba
  ),
  coef_rename = c(
    "r_t"                  = "Shock MP (r_t_hf)",
    "A_speed_lag1"         = "A_speed (t-1)",
    "inter_speed"          = "r_t × A_speed (t-1)",
    "A_herding_lag1"       = "A_herding (t-1)",
    "inter_herding"        = "r_t × A_herding (t-1)",
    "A_speed_net_lag1"     = "A_speed neto (t-1)",
    "inter_speed_net"      = "r_t × A_speed neto (t-1)",
    "A_herding_net_lag1"   = "A_herding neto (t-1)",
    "inter_herding_net"    = "r_t × A_herding neto (t-1)",
    "gdp_growth"           = "Crecimiento PBI",
    "ca_gdp"               = "Cuenta corriente/PBI"
  ),
  stars   = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map = c("nobs", "r.squared"),
  output  = "gt"
) %>%
  tab_header(
    title    = "Estimaciones del modelo de panel",
    subtitle = "Variable dependiente: Flujos de portafolio de equity (USD bn)"
  ) %>%
  tab_source_note(
    "SE clusterizados a nivel país. FE de país en todos los modelos.
     M9 interactúa el shock con la asignación de cluster (k=4).
     M6–M7: proxies construidas sobre flujos netos (assets − liabilities)."
  )

gtsave(tabla, here("reports", "figures", "05_tabla_estimaciones.png"))

# Verificar cobertura de proxies por grupo
panel |>
  group_by(country_group) |>
  summarise(
    n          = n(),
    na_speed   = mean(is.na(A_speed_lag1)),
    na_herding = mean(is.na(A_herding_lag1)),
    mean_speed = mean(A_speed_lag1, na.rm=TRUE),
    mean_Y     = mean(Y, na.rm=TRUE)
  )

# Añadir al 05_panel_estimation.R
panel_eme_only <- panel |> filter(country_group == "EME")

m2_eme <- feols(Y ~ r_t + A_speed_lag1 + inter_speed | iso3c,
                data = panel_eme_only, cluster = ~iso3c)

m3_eme <- feols(Y ~ r_t + A_herding_lag1 + inter_herding | iso3c,
                data = panel_eme_only, cluster = ~iso3c)

etable(m2, m2_eme, m3, m3_eme,
       headers = c("Full (30)", "EME-only (19)", "Full (30)", "EME-only (19)"))

panel <- panel |> mutate(r_t_cbi = -jk_CBI_med)

m2_cbi <- feols(Y ~ r_t_cbi + A_speed_lag1 + r_t_cbi:A_speed_lag1 | iso3c,
                data = panel, cluster = ~iso3c)