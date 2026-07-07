# =============================================================================
# 15_cot_mechanism.R
# Evidencia de mecanismo desde una fuente independiente al BIS: posiciones COT
# de Leveraged Funds en el contrato MSCI EM INDEX (#244042, ICE Futures).
#
# Extensión de 05_panel_estimation.R y 08_triple_interaccion.R.
# NO modifica scripts existentes (regla de inmutabilidad del pipeline).
#
# QUÉ APORTA ESTE SCRIPT
# ----------------------
# Las proxies BIS (A_speed, A_herding) son PAÍS-específicas y miden el
# comportamiento del sistema bancario/NBFI hacia cada EME. Los datos COT son
# una proxy AGREGADA y DIRECTA del posicionamiento especulativo apalancado
# sobre EMEs como clase de activo, observada en un mercado de futuros distinto
# al sistema BIS. Dos fuentes independientes que apuntan al mismo mecanismo:
# los traders apalancados (leveraged funds) ajustan su exposición sistemática
# a EMEs alrededor de los anuncios de la Fed.
#
#   - lev_norm_eot  : posición neta de Leveraged Funds al cierre del trimestre,
#                     normalizada por open interest total. Canal HERDING:
#                     nivel de exposición sistemática agregada a EMEs.
#   - speed_sum     : suma de los Delta(Lev_net/OI) calculados alrededor de cada
#                     reunión FOMC del trimestre. Canal VELOCIDAD: cuánto y en
#                     qué dirección se reposicionan los leveraged funds en la
#                     ventana de cada anuncio de la Fed.
#
# ROL EN EL PAPER
# ---------------
# Evidencia de mecanismo en SUBMUESTRA MODERNA (2011Q2-2024Q4), no variable de
# panel completo. La serie COT empieza en 2011Q2 -> NA para trimestres previos.
# Es COMPLEMENTO de las proxies BIS, no reemplazo.
#
# ADVERTENCIA DE IDENTIFICACION (leer antes de interpretar)
# ---------------------------------------------------------
# lev_norm_eot y speed_sum son INVARIANTES en el cross-section: idénticas para
# los 19 EMEs en cada trimestre. Implicaciones:
#   (a) NO se pueden usar FE de tiempo (period FE) en estos modelos: absorberían
#       por completo cualquier variable COT y el shock r_t. Solo FE de país.
#   (b) En las interacciones BASE (r_t x COT), el identificador es la covarianza
#       entre dos series agregadas (shock Fed y posición COT). Con T=55 efectivo,
#       la inferencia descansa en pocos grados de libertad temporales -> se
#       clusteriza a nivel TRIMESTRE (no país), porque la fuente de dependencia
#       es el tiempo, no la unidad. Interpretar con cautela: es una correlación
#       agregada condicional a FE de país, no un efecto causal país-específico.
#   (c) La TRIPLE interacción (r_t x A_speed_lag1 x speed_sum) SÍ recupera
#       variación cross-seccional vía A_speed_lag1 (país-específica). Es la pieza
#       mejor identificada del script: testea si el ajuste agregado de los
#       leveraged funds (speed_sum) MODERA el canal algorítmico BIS país por país.
#
# CONVENCION DE SIGNOS
# --------------------
# r_t = -r_t_hf  -> positivo = expansivo (validado con 2020Q1 = recortes Fed).
# Idéntica a 05_panel_estimation.R y 08_triple_interaccion.R.
# Las variables COT entran en niveles; las interacciones se construyen DESPUES
# de fijar el signo de r_t (regla de convención de signos del pipeline).
#
# Input:  data/external/cot_panel_ready.csv          (producido por el pipeline COT)
#         data/processed/panel_master_proxies_ext.csv (producido por 02b/03)
# Output: reports/figures/15_tabla_cot_base.png
#         reports/figures/15_tabla_cot_triple.png
#         reports/figures/15_cot_coverage.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_PROC   <- here("data", "processed")
DATA_EXT    <- here("data", "external")
FIGURES_DIR <- here("reports", "figures")


# ── 1. Cargar inputs ──────────────────────────────────────────────────────────
# Verificación de procedencia (regla RAP): cot_panel_ready.csv es producido por
# el pipeline COT (colapso trimestral de cot_msci_em_weekly.csv), no generado
# a mano. panel_master_proxies_ext.csv lo produce 02b/03.

cot_path   <- file.path(DATA_EXT,  "cot_panel_ready.csv")
panel_path <- file.path(DATA_PROC, "panel_master_proxies_ext.csv")

stopifnot(file.exists(cot_path), file.exists(panel_path))

cot <- read_csv(cot_path, show_col_types = FALSE) %>%
  # Solo las columnas que entran al panel. La key de merge es `date`
  # (primer día del trimestre), clase Date en ambos lados.
  select(
    date,
    lev_norm_eot,        # canal herding (nivel de exposición agregada)
    lev_norm_z_eot,      # versión z-scoreada (robustez)
    speed_sum,           # canal velocidad (ajuste alrededor de FOMC)
    speed_abs_max,       # magnitud máxima de ajuste intra-trimestre (robustez)
    oi_eot               # open interest (control de profundidad de mercado)
  )

message("COT cargado: ", nrow(cot), " trimestres (",
        format(min(cot$date)), " a ", format(max(cot$date)), ")")


# ── 2. Merge con el panel maestro ─────────────────────────────────────────────
# left_join por `date`: cada trimestre del panel recibe el MISMO vector COT para
# todos los países (COT es agregado). Trimestres pre-2011Q2 quedan con NA en las
# columnas COT -> caen del estimation sample, como debe ser (submuestra moderna).
#
# Muestra base: SOLO EMEs (regla del pipeline). Las AEs no entran aquí.
# Convención de signo de r_t idéntica a 05/08.

panel <- read_csv(panel_path, show_col_types = FALSE) %>%
  filter(country_group == "EME") %>%
  left_join(cot, by = "date") %>%
  mutate(
    period_id = as.integer(factor(date)),     # índice de tiempo (diagnóstico)
    Y         = portfolio_equity_usd_q / 1e9,  # USD bn para coeficientes legibles
    r_t       = -r_t_hf,                       # positivo = expansivo (ver cabecera)

    # ── Interacciones BASE: shock x posicionamiento COT agregado ──────────────
    # Construidas DESPUES de fijar el signo de r_t.
    inter_cot_herd  = r_t * lev_norm_eot,   # r_t x exposición sistemática (nivel)
    inter_cot_speed = r_t * speed_sum,      # r_t x velocidad de ajuste FOMC

    # ── Triple interacción: COT como MODERADOR del canal algorítmico BIS ──────
    # r_t x A_speed_lag1 (canal BIS país-específico) x speed_sum (ajuste COT
    # agregado). Recupera variación cross-seccional vía A_speed_lag1.
    # Hipótesis: en trimestres donde los leveraged funds se reposicionan fuerte
    # alrededor del FOMC (speed_sum alto), el canal algorítmico BIS se amplifica.
    tri_speed_cot   = r_t * A_speed_lag1 * speed_sum
  )

# Estimation sample: ventana COT + insumos del modelo base no-NA.
panel_est <- panel %>%
  filter(!is.na(Y), !is.na(r_t), !is.na(lev_norm_eot), !is.na(speed_sum))

message("\n=== ESTIMATION SAMPLE (EME x ventana COT) ===")
message("Obs:               ", nrow(panel_est))
message("Países:            ", n_distinct(panel_est$iso3c))
message("Trimestres:        ", n_distinct(panel_est$date))
message("Rango:             ", format(min(panel_est$date)), " a ",
        format(max(panel_est$date)))
message("Obs con A_speed_lag1 no-NA:   ", sum(!is.na(panel_est$A_speed_lag1)))
message("Obs con A_herding_lag1 no-NA: ", sum(!is.na(panel_est$A_herding_lag1)))


# ── 3. Modelos BASE: interacciones r_t x COT ──────────────────────────────────
# Solo FE de país (NO FE de tiempo: absorberían las variables COT agregadas).
# Cluster a nivel TRIMESTRE: la dependencia residual es temporal, no de unidad,
# porque el regresor de interés es común a todas las unidades en cada t.

# C1 — Baseline COT: shock + herding (nivel) + interacción
c1 <- feols(
  Y ~ r_t + lev_norm_eot + inter_cot_herd | iso3c,
  data    = panel_est,
  cluster = ~date
)

# C2 — Baseline COT: shock + velocidad (ajuste FOMC) + interacción
c2 <- feols(
  Y ~ r_t + speed_sum + inter_cot_speed | iso3c,
  data    = panel_est,
  cluster = ~date
)

# C3 — Ambos canales COT simultáneos
c3 <- feols(
  Y ~ r_t + lev_norm_eot + speed_sum +
    inter_cot_herd + inter_cot_speed | iso3c,
  data    = panel_est,
  cluster = ~date
)

# C4 — COT velocidad + control de profundidad de mercado (open interest, en log).
# oi_eot crece de ~40k (2011) a ~1.1M (2025): controla por crecimiento del
# mercado de futuros MSCI EM, que podría correlacionar con flujos sin ser el
# mecanismo. Construido aquí porque el modelo lo necesita; no entra en el panel.
panel_est <- panel_est %>% mutate(log_oi = log(oi_eot))
c4 <- feols(
  Y ~ r_t + speed_sum + inter_cot_speed + log_oi | iso3c,
  data    = panel_est,
  cluster = ~date
)

message("\nModelos base C1-C4 estimados.")


# ── 4. Modelo TRIPLE: COT modera el canal algorítmico BIS ─────────────────────
# Pieza mejor identificada (A_speed_lag1 aporta variación cross-seccional).
# Estructura de efectos marginales:
#   d Y / d r_t = b1 + b_inter_speed * A_speed_lag1
#                    + (b_inter_cot_speed + b_tri * A_speed_lag1) * speed_sum
# El coeficiente de tri_speed_cot testea si speed_sum reescala la pendiente del
# canal algorítmico BIS.

# Componentes de orden inferior (necesarios para interpretar la triple):
panel_est <- panel_est %>%
  mutate(
    inter_speed_bis = r_t * A_speed_lag1   # canal algorítmico BIS (de 05)
  )

# T1 — Triple completa con todos sus términos de orden inferior
t1 <- feols(
  Y ~ r_t + A_speed_lag1 + speed_sum +
    inter_speed_bis + inter_cot_speed +
    tri_speed_cot | iso3c,
  data    = panel_est,
  cluster = ~date
)

# T2 — Triple + pull factors (test de estabilidad del coeficiente triple)
t2 <- feols(
  Y ~ r_t + A_speed_lag1 + speed_sum +
    inter_speed_bis + inter_cot_speed +
    tri_speed_cot +
    gdp_growth + ca_gdp + vix | iso3c,
  data    = panel_est,
  cluster = ~date
)

message("Modelos triple T1-T2 estimados.")

g_t1 <- coef(t1)["tri_speed_cot"]
g_t2 <- coef(t2)["tri_speed_cot"]
message("\n=== ESTABILIDAD DEL COEFICIENTE TRIPLE (tri_speed_cot) ===")
message(sprintf("  T1 — sin pull factors:  %+.4f", g_t1))
message(sprintf("  T2 — con pull factors:  %+.4f", g_t2))
if (abs(g_t1) > 1e-10) {
  message(sprintf("  |Delta relativa|:       %.1f%%",
                  abs(g_t2 - g_t1) / abs(g_t1) * 100))
}


# ── 5. Tablas de resultados ───────────────────────────────────────────────────

coef_labels <- c(
  "r_t"             = "Shock MP (r_t_hf)",
  "lev_norm_eot"    = "COT Lev. net / OI  (herding)",
  "speed_sum"       = "COT speed_sum  (velocidad FOMC)",
  "inter_cot_herd"  = "r_t x COT herding",
  "inter_cot_speed" = "r_t x COT velocidad",
  "log_oi"          = "log(Open Interest)",
  "A_speed_lag1"    = "A_speed BIS (t-1)",
  "inter_speed_bis" = "r_t x A_speed BIS (t-1)",
  "tri_speed_cot"   = "r_t x A_speed BIS (t-1) x COT velocidad",
  "gdp_growth"      = "Crecimiento PBI",
  "ca_gdp"          = "Cuenta corriente / PBI",
  "vix"             = "VIX"
)

# 5a. Tabla de interacciones base
tabla_base <- modelsummary(
  list(
    "C1 — Herding"        = c1,
    "C2 — Velocidad"      = c2,
    "C3 — Ambos"          = c3,
    "C4 — Vel. + log(OI)" = c4
  ),
  coef_rename = coef_labels,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "COT como evidencia de mecanismo: interacciones base",
    subtitle = "Variable dependiente: Flujos de portafolio de equity (USD bn) — EMEs, 2011Q2-2024Q4"
  ) %>%
  tab_source_note(
    "Fuente COT: Leveraged Funds, contrato MSCI EM INDEX (#244042, ICE Futures).
     SE clusterizados a nivel TRIMESTRE (las variables COT son comunes a todas las
     unidades en cada t; la dependencia residual es temporal). FE de país en todos
     los modelos; NO se incluyen FE de tiempo porque absorberían las variables COT.
     r_t: positivo = expansivo (validado con 2020Q1). Interpretar como correlación
     agregada condicional a FE de país, no como efecto causal país-específico."
  )

gtsave(tabla_base, file.path(FIGURES_DIR, "15_tabla_cot_base.png"))
message("\nGuardada: reports/figures/15_tabla_cot_base.png")

# 5b. Tabla de triple interacción
tabla_triple <- modelsummary(
  list(
    "T1 — Triple"            = t1,
    "T2 — Triple + pull"     = t2
  ),
  coef_rename = coef_labels,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "COT como moderador del canal algorítmico BIS",
    subtitle = "Triple interacción r_t x A_speed (BIS, t-1) x COT velocidad — EMEs, 2011Q2-2024Q4"
  ) %>%
  tab_source_note(
    "El coeficiente de la triple interacción testea si el ajuste agregado de los
     leveraged funds alrededor del FOMC (COT speed_sum) reescala la pendiente del
     canal algorítmico BIS país-específico (A_speed). Esta especificación recupera
     variación cross-seccional vía A_speed (t-1). T2 agrega pull factors como test
     de estabilidad. SE clusterizados a nivel trimestre; FE de país."
  )

gtsave(tabla_triple, file.path(FIGURES_DIR, "15_tabla_cot_triple.png"))
message("Guardada: reports/figures/15_tabla_cot_triple.png")


# ── 6. Diagnóstico de cobertura ───────────────────────────────────────────────
# Documenta visualmente que COT cubre solo la submuestra moderna y cómo se
# relaciona el posicionamiento agregado con los flujos EME promedio.

# 6a. Cobertura temporal: trimestres con/sin COT por país
cobertura <- panel %>%
  filter(!is.na(Y)) %>%
  group_by(date) %>%
  summarise(
    n_paises   = n(),
    tiene_cot  = as.integer(all(!is.na(lev_norm_eot))),
    Y_mean     = mean(Y, na.rm = TRUE),
    lev_norm   = first(lev_norm_eot),
    speed_sum  = first(speed_sum),
    .groups    = "drop"
  )

message("\n=== COBERTURA COT ===")
message("Trimestres con flujos:           ", nrow(cobertura))
message("Trimestres con COT (>=2011Q2):   ", sum(cobertura$tiene_cot))
message("Trimestres sin COT (pre-2011Q2): ", sum(cobertura$tiene_cot == 0))

# 6b. Serie del posicionamiento COT vs flujos EME promedio
# Eje X = fecha (regla del pipeline: datos trimestrales usan variable fecha).
p_cov <- cobertura %>%
  filter(tiene_cot == 1) %>%
  select(date, `Flujos EME (prom., USD bn)` = Y_mean,
         `COT Lev. net / OI` = lev_norm) %>%
  pivot_longer(-date) %>%
  ggplot(aes(x = date, y = value)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
  geom_line(linewidth = 0.8, color = "#2166ac") +
  facet_wrap(~name, ncol = 1, scales = "free_y") +
  labs(
    title    = "Posicionamiento COT agregado vs. flujos de portafolio EME",
    subtitle = "Submuestra moderna 2011Q2-2024Q4 — Leveraged Funds, MSCI EM INDEX",
    x        = NULL, y = NULL,
    caption  = "COT: posición neta de Leveraged Funds / open interest. Flujos: promedio entre EMEs."
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold"))

ggsave(file.path(FIGURES_DIR, "15_cot_coverage.png"),
       p_cov, width = 9, height = 6, dpi = 150)
message("Guardada: reports/figures/15_cot_coverage.png")


# ── 7. Consola: tablas resumidas ──────────────────────────────────────────────
message("\n=== INTERACCIONES BASE (C1-C4) ===")
etable(c1, c2, c3, c4, dict = coef_labels,
       fitstat = c("n", "r2"), tex = FALSE)

message("\n=== TRIPLE INTERACCION (T1-T2) ===")
etable(t1, t2, dict = coef_labels,
       fitstat = c("n", "r2"), tex = FALSE)

message("\n15_cot_mechanism.R — secciones base completadas.")


# ── 8. EXPLORACIÓN: COT Shift-Share (cot_w_it = w_it × lev_t) ────────────────
# ADVERTENCIA: ejercicio exploratorio. Ver diagnóstico en docs/sessions/2026-06-14.md.
#
# cot_w_it = w_it × lev_norm_eot_t, donde w_it = peso predeterminado del país
# en el índice MSCI EM (step function sin look-ahead) y lev_norm_eot_t = posición
# neta de Leveraged Funds normalizada. Al variar por (iso3c, date), permite FE de
# tiempo — a diferencia del resto del script donde las variables COT son invariantes
# en el cross-section.
#
# DIFERENCIAS RESPECTO A C1-C4 / T1-T2:
#   - Merge por (iso3c, date) en lugar de solo (date).
#   - FE de tiempo (date) incluidos: la interacción r_t:cot_w retiene variación
#     cross-seccional via w_it.
#   - Cluster a nivel PAÍS (~iso3c): la heterogeneidad residual es cross-seccional,
#     no temporal. Distinto del cluster ~date del resto del script.
#   - ARG reconstruido con peso variable (ver abajo): N=19 países.
#
# ADVERTENCIA DE IDENTIFICACIÓN:
#   ~92% de la variación de cot_w es temporal (SD within=0.006 vs between=0.002).
#   Las series de los big-5 (CHN,IND,BRA,ZAF,RUS) correlacionan >0.85 entre sí.
#   ARG es la excepción: su cot_w es cero antes de 2019Q3 y después de 2021Q4,
#   con el switch determinado por decisiones exógenas de MSCI (no por flujos).
#   Es la fuente de variación cross-seccional más limpia del instrumento.

ss_path <- file.path(DATA_EXT, "cot_shift_share.csv")
stopifnot(file.exists(ss_path))

ss_full <- read_csv(ss_path, show_col_types = FALSE)

# ARG: reconstruir con peso step-function capturando la inclusión/exclusión MSCI EM.
#   Inclusión exógena: reclasificación Frontier → EM, efectiva 2019Q3 (rebalanceo
#   MSCI de junio 2019, tras el Annual Market Classification Review de mayo 2019).
#   Exclusión exógena: reclasificación de vuelta a Standalone Market, anunciada
#   feb-2021, efectiva después del rebalanceo de nov-2021 → último trimestre en el
#   índice = 2021Q4 (2021-10-01). Peso ≈ 0.3% al momento de inclusión.
#   cot_w_ARG = 0 fuera de la ventana → la interacción r_t:cot_w solo se identifica
#   desde la ventana del evento, no desde correlación temporal continua.
arg_incl_start <- as.Date("2019-07-01")  # 2019Q3
arg_incl_end   <- as.Date("2021-10-01")  # 2021Q4
arg_msci_wt    <- 0.003                  # ~0.3% MSCI EM; refinable con datos exactos

lev_q <- ss_full %>%
  distinct(date, lev_norm_eot) %>%
  arrange(date)

arg_rows <- lev_q %>%
  mutate(
    iso3c       = "ARG",
    msci_weight = if_else(date >= arg_incl_start & date <= arg_incl_end,
                          arg_msci_wt, 0),
    cot_w       = msci_weight * lev_norm_eot,
    cot_w_z     = (cot_w - mean(cot_w)) / sd(cot_w)
  ) %>%
  select(date, iso3c, msci_weight, cot_w, cot_w_z)

# Construir rezago POR PAÍS antes del merge (evita el gotcha de lag post-filter)
ss_raw <- ss_full %>%
  select(date, iso3c, msci_weight, cot_w, cot_w_z) %>%
  bind_rows(arg_rows) %>%
  group_by(iso3c) %>%
  arrange(date) %>%
  mutate(
    cot_w_lag1   = lag(cot_w),
    cot_w_z_lag1 = lag(cot_w_z)
  ) %>%
  ungroup()

# Re-leer el panel maestro: evitar conflictos de columnas con el merge COT anterior
# (lev_norm_eot / lev_speed_sum aparecen en ambos CSVs). Solo EMEs; Y y r_t
# siguen la misma convención de signos que el resto del script.
panel_ss <- read_csv(panel_path, show_col_types = FALSE) %>%
  filter(country_group == "EME") %>%
  mutate(
    Y   = portfolio_equity_usd_q / 1e9,
    r_t = -r_t_hf
  ) %>%
  left_join(ss_raw, by = c("iso3c", "date"))

panel_ss_est <- panel_ss %>%
  filter(!is.na(Y), !is.na(r_t), !is.na(cot_w_lag1))

message("\n=== SHIFT-SHARE: MUESTRA DE ESTIMACIÓN ===")
message("Obs:      ", nrow(panel_ss_est))
message("Países:   ", n_distinct(panel_ss_est$iso3c),
        " (ARG: peso variable; 0 fuera de 2019Q3-2021Q4; inclusión/exclusión MSCI exógena)")
message("Rango:    ", format(min(panel_ss_est$date)),
        " a ", format(max(panel_ss_est$date)))
message("Sin CHN:  ", sum(panel_ss_est$iso3c != "CHN"), " obs")

# ── SS1 — Todos los países (escala original) ──────────────────────────────────
# cot_w ∈ [-0.05, 0.05]: coeficientes ~-1900, inflados por escala diminuta.
# Ver SS1z para interpretación por-SD.
ss1 <- feols(
  Y ~ r_t * cot_w_lag1 + gdp_growth + ca_gdp + vix | iso3c + date,
  data    = panel_ss_est,
  cluster = ~iso3c
)

# ── SS1z — Todos los países (cot_w estandarizado) ────────────────────────────
# Coeficiente = efecto de 1 SD de cot_w sobre la respuesta del flujo al shock Fed.
# Preferred spec para reportar.
ss1z <- feols(
  Y ~ r_t * cot_w_z_lag1 + gdp_growth + ca_gdp + vix | iso3c + date,
  data    = panel_ss_est,
  cluster = ~iso3c
)

# ── SS2 — Sin China (escala original) ─────────────────────────────────────────
# Test de robustez: ¿el efecto sobrevive si se excluye el país con mayor variación
# de cot_w (SD_CHN ~0.02, ~3x el siguiente)?
ss2 <- feols(
  Y ~ r_t * cot_w_lag1 + gdp_growth + ca_gdp + vix | iso3c + date,
  data    = panel_ss_est %>% filter(iso3c != "CHN"),
  cluster = ~iso3c
)

# ── SS2z — Sin China (estandarizado) ─────────────────────────────────────────
ss2z <- feols(
  Y ~ r_t * cot_w_z_lag1 + gdp_growth + ca_gdp + vix | iso3c + date,
  data    = panel_ss_est %>% filter(iso3c != "CHN"),
  cluster = ~iso3c
)

message("Modelos SS1/SS1z/SS2/SS2z estimados.")
message(sprintf("  SS1  r_t:cot_w_lag1   = %.3f  (SE %.3f)",
                coef(ss1)["r_t:cot_w_lag1"],   se(ss1)["r_t:cot_w_lag1"]))
message(sprintf("  SS1z r_t:cot_w_z_lag1 = %.3f  (SE %.3f)",
                coef(ss1z)["r_t:cot_w_z_lag1"], se(ss1z)["r_t:cot_w_z_lag1"]))
message(sprintf("  SS2  r_t:cot_w_lag1   = %.3f  (SE %.3f)  [sin CHN]",
                coef(ss2)["r_t:cot_w_lag1"],   se(ss2)["r_t:cot_w_lag1"]))
message(sprintf("  SS2z r_t:cot_w_z_lag1 = %.3f  (SE %.3f)  [sin CHN]",
                coef(ss2z)["r_t:cot_w_z_lag1"], se(ss2z)["r_t:cot_w_z_lag1"]))

# ── Tabla comparativa ─────────────────────────────────────────────────────────
coef_labels_ss <- c(
  "r_t"            = "Shock MP (r_t)",
  "cot_w_lag1"     = "COT shift-share w (t-1)",
  "cot_w_z_lag1"   = "COT shift-share w_z (t-1)",
  "r_t:cot_w_lag1"   = "r_t x COT w (t-1)",
  "r_t:cot_w_z_lag1" = "r_t x COT w_z (t-1)",
  "gdp_growth"     = "Crecimiento PBI",
  "ca_gdp"         = "Cuenta corriente / PBI",
  "vix"            = "VIX"
)

tabla_ss <- modelsummary(
  list(
    "SS1 — Todos (raw)"   = ss1,
    "SS1z — Todos (z)"    = ss1z,
    "SS2 — Sin CHN (raw)" = ss2,
    "SS2z — Sin CHN (z)"  = ss2z
  ),
  coef_rename = coef_labels_ss,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "EXPLORACIÓN: COT Shift-Share — r_t x (w_it x lev_t)",
    subtitle = "FE país + FE trimestre; SE clust. país; Y = equity USD bn; EMEs 2011Q2-2024Q4"
  ) %>%
  tab_source_note(
    "ADVERTENCIA: ejercicio exploratorio. cot_w_it = w_it (peso MSCI EM, predeterminado)
     x lev_norm_eot_t (posición Lev. Funds, común a todos los países). ARG incluido
     con peso variable: 0 antes de 2019Q3 y después de 2021Q4, ~0.3% durante la
     membresía MSCI EM (switch exógeno, reclasificación MSCI). ~92% de la variación
     de cot_w es temporal; series de big-5 correlacionan >0.85 entre sí — ARG es la
     fuente de variación cross-seccional más limpia (step-function). SS2/SS2z excluyen
     CHN. N=19 países. Escala raw: cot_w ∈ [-0.05, 0.05], coefs. inflados; preferir
     columnas z. Fuente: ICE Futures / CFTC Commitments of Traders."
  )

gtsave(tabla_ss, file.path(FIGURES_DIR, "15_tabla_cot_shiftshare.png"))
message("Guardada: reports/figures/15_tabla_cot_shiftshare.png")

message("\n15_cot_mechanism.R completado.")
