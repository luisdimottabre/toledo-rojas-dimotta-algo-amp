# =============================================================================
# 11_eme_vs_ae_comparison.R
# Test de falsificación: EME vs. Economías Avanzadas
#
# Hipótesis central (Toledo, Prop. 3): el umbral de amplificación φ* es más
# bajo en EMEs (menor liquidez de mercado). Predicción falsificable: γ_AE ≈ 0
# y estadísticamente distinto de γ_EME.
#
# Estructura:
#   Bloque 1 — Diagnóstico de potencia (sd de proxies por grupo)
#   Bloque 2 — Modelos base (M2/M7 equiv. de 05) por submuestra
#   Bloque 3 — Modelos de triple interacción (equiv. MT1–MT3 de 08) por submuestra
#   Bloque 4 — Test formal de diferencia: pooled con EME_dummy × triple
#   Bloque 5 — Tablas y outputs
#
# Input:  data/processed/panel_master_proxies.csv  (30 países: 19 EME + 11 AE)
# Output: reports/figures/tabla_eme_vs_ae_base.png
#         reports/figures/tabla_eme_vs_ae_triple.png
#         reports/figures/tabla_eme_vs_ae_pooled.png
#
# Convención de signos:
#   r_t   : positivo = expansivo (r_t = -r_t_hf, verificado 2020Q1)
#   Crisis_t: VIX > 30 (pre-comprometido; 9 trimestres globales en 4 episodios)
#   γ < 0 en crisis = amplificación algorítmica
# =============================================================================
library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)
#library(fwildclusterboot)
 
DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")


# ── 1. Cargar panel completo (30 países) ──────────────────────────────────────
panel_full <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                                                show_col_types = FALSE) %>%
   mutate(
       Y        = portfolio_equity_usd_q / 1e9,
       r_t      = -r_t_hf,
       crisis_d = as.integer(vix > 30),
           # Interacciones dobles
       inter_speed   = r_t * A_speed_lag1,
       inter_herding = r_t * A_herding_lag1,
           # Interacciones de régimen
       r_crisis          = r_t      * crisis_d,
       A_speed_crisis    = A_speed_lag1   * crisis_d,
       A_herding_crisis  = A_herding_lag1 * crisis_d,
           # Triple interacción (γ — hipótesis central)
       tri_speed   = r_t * A_speed_lag1   * crisis_d,
       tri_herding = r_t * A_herding_lag1 * crisis_d,
           # Dummy de grupo para el test pooled (Bloque 4)
       eme_d = as.integer(country_group == "EME")
     ) %>%
   filter(!is.na(Y), !is.na(r_t))

panel_eme <- panel_full %>% filter(country_group == "EME")
panel_ae  <- panel_full %>% filter(country_group == "AE")

# ── 2. Diagnóstico de potencia ────────────────────────────────────────────────
# Si sd(A_speed_lag1) en AEs << EMEs, un γ_AE "no significativo" es
# falta de variación, no ausencia de efecto — hay que decirlo en el paper.

message("\n── Diagnóstico de potencia (sd de proxies por grupo) ──")
panel_full %>%
   group_by(country_group) %>%
  summarise(
    n_obs          = n(),
    n_paises       = n_distinct(iso3c),
    n_crisis_obs   = sum(crisis_d, na.rm = TRUE),
    sd_A_speed     = round(sd(A_speed_lag1,   na.rm = TRUE), 3),
    sd_A_herding   = round(sd(A_herding_lag1, na.rm = TRUE), 3),
    mean_Y         = round(mean(Y, na.rm = TRUE), 2),
    sd_Y           = round(sd(Y,   na.rm = TRUE), 2)
    ) %>%
  print()

message("\nNOTA: si sd_A_speed(AE) << sd_A_speed(EME), el test AE tiene poca",
           " potencia — reportarlo en el paper junto con los resultados.")

# ── 3. Modelos base — equivalentes a M2 y M7 de 05 ───────────────────────────
# M2: Y ~ r_t + A_speed + r_t*A_speed | iso3c
# M7: Y ~ r_t + A_herding + r_t*A_herding | iso3c

b_eme_speed <- feols(
  Y ~ r_t + A_speed_lag1 + inter_speed | iso3c,
  data    = panel_eme,
  cluster = ~iso3c
  )

b_ae_speed <- feols(
     Y ~ r_t + A_speed_lag1 + inter_speed | iso3c,
     data    = panel_ae,
     cluster = ~iso3c
   )

b_eme_herding <- feols(
     Y ~ r_t + A_herding_lag1 + inter_herding | iso3c,
     data    = panel_eme,
     cluster = ~iso3c
   )

b_ae_herding <- feols(
     Y ~ r_t + A_herding_lag1 + inter_herding | iso3c,
     data    = panel_ae,
     cluster = ~iso3c
   )

message("\nModelos base EME/AE estimados.")


# ── 4. Modelos de triple interacción — equivalentes a MT1–MT3 de 08 ───────────

# MT1 equiv. — Speed, por submuestra
t_eme_speed <- feols(
  Y ~ r_t + crisis_d + r_crisis +
     A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed | iso3c,
  data    = panel_eme,
  cluster = ~iso3c
  )

t_ae_speed <- feols(
     Y ~ r_t + crisis_d + r_crisis +
         A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed | iso3c,
     data    = panel_ae,
     cluster = ~iso3c
   )

# MT2 equiv. — Herding, por submuestra
t_eme_herding <- feols(
     Y ~ r_t + crisis_d + r_crisis +
         A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
     data    = panel_eme,
     cluster = ~iso3c
   )

t_ae_herding <- feols(
     Y ~ r_t + crisis_d + r_crisis +
         A_herding_lag1 + A_herding_crisis + inter_herding + tri_herding | iso3c,
     data    = panel_ae,
     cluster = ~iso3c
   )



message("Modelos triple interacción EME/AE estimados.")

# ── 5. Test formal de diferencia — pooled con EME_dummy ───────────────────────
# El coeficiente de eme_d:tri_speed testa H₀: γ_EME = γ_AE
#
# ADVERTENCIA (Contract §1.2): R² pooled << R² EME-only porque los flujos AE
# dominan la varianza. El test formal es válido; el γ pooled no es la spec base.
# Reportar el coeficiente del término de diferencia, no γ pooled como resultado.

panel_pooled <- panel_full %>%
     filter(!is.na(A_speed_lag1)) %>%
     mutate(
         # Términos de interacción adicionales para el test de diferencia
         eme_r_t           = eme_d * r_t,
         eme_crisis_d      = eme_d * crisis_d,
         eme_r_crisis      = eme_d * r_crisis,
         eme_A_speed       = eme_d * A_speed_lag1,
         eme_A_speed_crisis= eme_d * A_speed_crisis,
         eme_inter_speed   = eme_d * inter_speed,
         eme_tri_speed     = eme_d * tri_speed      # ← test: γ_EME − γ_AE
       )

# Pooled speed: la AE es la base; eme_tri_speed captura la diferencia
p_speed <- feols(
  Y ~ r_t + crisis_d + r_crisis +
     A_speed_lag1 + A_speed_crisis + inter_speed + tri_speed +
     eme_d + eme_r_t + eme_crisis_d + eme_r_crisis +
     eme_A_speed + eme_A_speed_crisis + eme_inter_speed + eme_tri_speed | iso3c,
     data    = panel_pooled,
     cluster = ~iso3c
)

message("Modelo pooled (test formal de diferencia) estimado.")
message("  Coef eme_tri_speed (γ_EME − γ_AE): ",
             round(coef(p_speed)["eme_tri_speed"], 3),
            "  SE: ", round(se(p_speed)["eme_tri_speed"], 3))

# ── 6. Tablas ─────────────────────────────────────────────────────────────────

# ── 6a. Tabla base: M2/M7 EME vs AE ──────────────────────────────────────────
coef_base <- c(
     "r_t"            = "Shock MP  (α)",
     "A_speed_lag1"   = "A_speed (t-1)  (β)",
     "inter_speed"    = "r_t × A_speed (t-1)  (γ)",
     "A_herding_lag1" = "A_herding (t-1)  (β)",
     "inter_herding"  = "r_t × A_herding (t-1)  (γ)"
   )

tabla_base <- modelsummary(
     list(
         "EME — Speed"    = b_eme_speed,
         "AE — Speed"     = b_ae_speed,
         "EME — Herding"  = b_eme_herding,
         "AE — Herding"   = b_ae_herding
       ),
     coef_rename = coef_base,
     stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
     gof_map     = c("nobs", "r.squared"),
     output      = "gt"
   ) %>%
     tab_header(
         title    = "Falsificación EME vs. AE — Modelo base",
         subtitle = "Variable dependiente: Flujos de portafolio de equity (USD bn)"
       ) %>%
     tab_spanner(label = "Speed", columns = 2:3) %>%
     tab_spanner(label = "Herding", columns = 4:5) %>%
     tab_source_note(
         "SE clusterizados a nivel país. FE de país absorbidos.
        AE = 11 economías avanzadas (test de falsificación, Toledo Prop. 3).
        Si γ_AE ≈ 0 y γ_EME < 0: consistente con especificidad del mecanismo a EMEs.
        Crisis = VIX>30. Convención r_t: positivo = expansivo."
       )

gtsave(tabla_base,
                   here("reports", "figures", "11_tabla_eme_vs_ae_base.png"))

message("Tabla base guardada: reports/figures/tabla_eme_vs_ae_base.png")


 # ── 6b. Tabla triple interacción: MT1/MT2 EME vs AE ──────────────────────────

coef_triple <- c(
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
     "tri_herding"      = "r_t × A_herding (t-1) × Crisis  [γ]"
   )

tabla_triple <- modelsummary(
     list(
         "EME — Speed"   = t_eme_speed,
         "AE — Speed"    = t_ae_speed,
         "EME — Herding" = t_eme_herding,
         "AE — Herding"  = t_ae_herding
       ),
     coef_rename = coef_triple,
     stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
     gof_map     = c("nobs", "r.squared"),
     output      = "gt"
   ) %>%
     tab_header(
         title    = "Falsificación EME vs. AE — Triple interacción",
         subtitle = "Variable dependiente: Flujos de portafolio de equity (USD bn)"
       ) %>%
     tab_spanner(label = "Speed", columns = 2:3) %>%
     tab_spanner(label = "Herding", columns = 4:5) %>%
     tab_source_note(
         "SE clusterizados a nivel país. FE de país absorbidos.
            γ [triple interacción] es el test central: amplificación algorítmica en crisis.
            Predicción de Toledo Prop. 3: γ_EME < 0, γ_AE ≈ 0.
            Si γ_AE ≠ 0 y de signo igual a γ_EME, el mecanismo no es específico a EMEs.
            Crisis = VIX>30 (9 trimestres globales). Convención r_t: positivo = expansivo.
         AE: N=11 clusters — SE clusterizados 
  imprecisos, los γ_AE no son interpretables como evidencia de ausencia de efecto."
       )

gtsave(tabla_triple,
                   here("reports", "figures", "11_tabla_eme_vs_ae_triple.png"))

message("Tabla triple guardada: reports/figures/tabla_eme_vs_ae_triple.png")


# ── 6c. Tabla del test formal de diferencia ───────────────────────────────────
# Solo reporta los coeficientes clave del modelo pooled para no sobrecargar.
# El término eme_tri_speed es el test de H₀: γ_EME = γ_AE.

coef_pooled <- c(
     "tri_speed"     = "γ_AE  (r_t × A_speed × Crisis, base AE)",
     "eme_tri_speed" = "Δγ = γ_EME − γ_AE  [test de diferencia]",
     "r_t"           = "Shock MP (AE base)",
     "eme_r_t"       = "Shock MP × EME_dummy"
   )

tabla_pooled <- modelsummary(
     list("Pooled — Test de diferencia" = p_speed),
     coef_map    = coef_pooled,
     stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
     gof_map     = c("nobs", "r.squared"),
     output      = "gt"
   ) %>%
     tab_header(
         title    = "Test formal: H₀: γ_EME = γ_AE",
         subtitle = "Modelo pooled — Speed (30 países, EME + AE)"
       ) %>%
     tab_source_note(
         "Muestra pooled 30 países. AE es la categoría base; EME_dummy=1 para EMEs.
            Δγ = coeficiente de EME_dummy × r_t × A_speed × Crisis: si p < 0.1, γ_EME ≠ γ_AE.
            ADVERTENCIA: R² pooled << R² EME-only (flujos AE dominan la varianza, Contract §1.2)
          . Usar solo como test formal de diferencia, no como especificación principal.
            Crisis = VIX>30. SE clusterizados a nivel país."
       )
gtsave(tabla_pooled, here("reports", "figures", "11_tabla_eme_vs_ae_pooled.png"))

message("Tabla pooled guardada: reports/figures/tabla_eme_vs_ae_pooled.png")
message("\n── Script 11 completado ──")
