# =============================================================================
# ESTADO: CERRADO (2026-08-02) -- senal direccional NO significativa bajo
# permutacion. NO profundizar esta linea sin datos/diseno nuevos.
#
# Los 8 chequeos leave-one-out/individuales (Seccion 7) dan gamma < 0 en todos
# los casos -- no es la historia de un solo pais. Pero la inferencia por
# permutacion (Seccion 8, la que corresponde con G=10-13 clusters, no la
# asintotica cluster-robust estandar) da p=0.35-0.48 en ES1/ES2/ES3: el gamma
# observado NO se distingue de reasignar aleatoriamente que pais recibe que
# fecha de tratamiento. Los p-values cluster-robust marginales (~0.08-0.11)
# reportados en la Seccion 3 estaban inflados por el problema de pocos
# clusters -- no reflejan significancia real. Ver docs/sessions/ o el chat que
# origino este script para el detalle completo de la discusion.
# Veredicto: senal consistente en signo, no significativa. Mencionar como
# footnote de robustez ("direccionalmente consistente, no significativo bajo
# permutacion"), no como resultado independiente del paper. Callaway-Sant'Anna
# no resolveria esto -- el problema es poder (N=2-5 tratados), no sesgo de TWFE.
# =============================================================================

# =============================================================================
# 19_colocation_event_study.R
# Chequeo de robustez de identificacion: triple interaccion r_t x Post_Colo_it
# x Crisis_t, usando fechas de habilitacion regulatoria/exchange de
# colocation-DMA (fuente independiente del BIS LBS) en vez de A_herding.
#
# ANEXO -- NO esta en 00_master.R, igual que 15_cot_mechanism.R y
# 16_vix_leveraged_check.R. Extension de 08_triple_interaccion.R; NO modifica
# ese script (regla de inmutabilidad del pipeline).
#
# PARA QUE SIRVE ESTE SCRIPT
# --------------------------
# El resultado central del paper (08_triple_interaccion.R, MT2) es
# r_t x A_herding_lag1 x Crisis_t con gamma negativo y significativo. A_herding
# se construye a partir de estadisticas BIS LBS -- la critica obvia es que el
# patron podria ser un artefacto de como se construyo esa proxy. Este script
# testea si el MISMO patron de amplificacion aparece reemplazando A_herding_lag1
# por Post_Colo_it: un dummy escalonado (staggered) basado en fechas de eventos
# regulatorios/de exchange documentadas externamente, ver
# docs/"Regulatory Enablement of Colocation, DMA and Algorithmic_HFT Access in
# 19 Emerging Markets...".md. Si gamma mantiene el signo, es evidencia mas
# dificil de descartar como artefacto de la proxy BIS. Si no, no hay mucho mas
# que profundizar por esta linea -- de eso se trata este "script de prueba".
#
# TRES ESPECIFICACIONES (paises tratados de interes, todas comparten los 8
# paises "tier 0" -- tratados con fecha propia pero no clasificados tier 1/2 --
# como comparacion escalonada dentro del panel):
#   ES1 -- Tier 1 solo:        India, Sudafrica, Polonia      (mas limpio)
#   ES2 -- Tier 2 solo:        Brasil, Mexico                 (segundo nivel)
#   ES3 -- Tier 1 + Tier 2:    los 5 paises juntos             (combinado)
#
# ADVERTENCIA DE IDENTIFICACION (leer antes de interpretar resultados)
# ----------------------------------------------------------------------
# Ver cabecera de F_colocation_treatment.R para el detalle de tiers y exclusion
# de paises confundidos (tier 3: China, Rusia, Chile, Colombia, Peru, Vietnam
# -- dropeados del panel enteramente, ni tratados ni controles).
#
# Este es un diseno de ADOPCION ESCALONADA, no tratado-vs-nunca-tratado: todos
# los paises del panel (tier 0/1/2) terminan adoptando colocation/DMA en algun
# momento de la muestra. TWFE con adopcion escalonada puede pesar negativamente
# comparaciones entre unidades ya tratadas (Goodman-Bacon, 2021). Con solo 3
# paises tier-1 y 2 tier-2, el objetivo es ver si el SIGNO del patron se
# sostiene -- NO es una estimacion causal insesgada del efecto de colocation.
# No usar gamma de este script como resultado principal del paper sin correr
# antes un estimador robusto a adopcion escalonada (Callaway-Sant'Anna) si la
# linea se profundiza.
#
# CONVENCION DE SIGNOS
# --------------------
# r_t = -r_t_hf -> positivo = expansivo (verificado con 2020Q1, identico a
# 08_triple_interaccion.R y 15_cot_mechanism.R). Post_Colo_it es 0/1, sin
# convencion de signo propia. Interacciones construidas DESPUES de fijar el
# signo de r_t.
#
# Input:  data/interim/panel_colocation_treatment.csv
#         (producido por F_colocation_treatment.R, parte del RAP)
# Output: reports/figures/19_tabla_colocation_event_study.png
#         reports/figures/19_colocation_timeline.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_INT    <- here("data", "interim")
FIGURES_DIR <- here("reports", "figures")


# -- 1. Cargar y preparar -----------------------------------------------------
# Verificacion de procedencia (regla RAP): panel_colocation_treatment.csv es
# producido por F_colocation_treatment.R, no generado a mano.

panel_path <- file.path(DATA_INT, "panel_colocation_treatment.csv")
stopifnot(file.exists(panel_path))

panel <- read_csv(panel_path, show_col_types = FALSE) %>%
  mutate(
    Y = portfolio_equity_usd_q / 1e9,

    # Shock monetario: negado para convencion estandar (positivo = expansivo)
    # Identico a 08_triple_interaccion.R / 15_cot_mechanism.R
    r_t = -r_t_hf,

    crisis_d = as.integer(vix > 30),

    # -- Interacciones dobles --------------------------------------------------
    r_crisis           = r_t * crisis_d,
    Post_Colo_crisis   = Post_Colo_it * crisis_d,
    inter_colo         = r_t * Post_Colo_it,

    # -- Triple interaccion: gamma, el coeficiente de interes -------------------
    tri_colo           = r_t * Post_Colo_it * crisis_d
  ) %>%
  filter(!is.na(Y), !is.na(r_t))

message("Obs disponibles (13 paises no confundidos): ", nrow(panel))
message("  Crisis (VIX>30): ", sum(panel$crisis_d == 1))
message("  Normales:        ", sum(panel$crisis_d == 0))


# -- 2. Tres muestras (tier 0 = comparacion escalonada, siempre presente) -----

sample_es1 <- panel %>% filter(tier %in% c(0, 1))  # Tier 1 solo
sample_es2 <- panel %>% filter(tier %in% c(0, 2))  # Tier 2 solo
sample_es3 <- panel %>% filter(tier %in% c(0, 1, 2))  # Combinado

message("\n=== COMPOSICION DE MUESTRAS ===")
message("ES1 (tier 1 + tier 0): ", n_distinct(sample_es1$iso3c), " paises, ",
        nrow(sample_es1), " obs")
message("ES2 (tier 2 + tier 0): ", n_distinct(sample_es2$iso3c), " paises, ",
        nrow(sample_es2), " obs")
message("ES3 (tier 1+2 + tier 0): ", n_distinct(sample_es3$iso3c), " paises, ",
        nrow(sample_es3), " obs")


# -- 3. Modelos de triple interaccion -----------------------------------------
# Misma estructura que MT2 en 08_triple_interaccion.R, reemplazando
# A_herding_lag1 por Post_Colo_it. Solo FE de pais (r_t y crisis_d son
# comunes a todas las unidades en cada trimestre, igual que en 08).

es1 <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    Post_Colo_it + Post_Colo_crisis + inter_colo + tri_colo | iso3c,
  data    = sample_es1,
  cluster = ~iso3c
)

es2 <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    Post_Colo_it + Post_Colo_crisis + inter_colo + tri_colo | iso3c,
  data    = sample_es2,
  cluster = ~iso3c
)

es3 <- feols(
  Y ~ r_t + crisis_d + r_crisis +
    Post_Colo_it + Post_Colo_crisis + inter_colo + tri_colo | iso3c,
  data    = sample_es3,
  cluster = ~iso3c
)

message("\nModelos ES1-ES3 estimados.")

g1 <- coef(es1)["tri_colo"]; g2 <- coef(es2)["tri_colo"]; g3 <- coef(es3)["tri_colo"]
message("\n=== COMPARACION DEL COEFICIENTE TRIPLE (tri_colo) ===")
message(sprintf("  ES1 -- tier 1 (India/Sudafrica/Polonia):  %+.4f (SE %.4f)",
                g1, se(es1)["tri_colo"]))
message(sprintf("  ES2 -- tier 2 (Brasil/Mexico):            %+.4f (SE %.4f)",
                g2, se(es2)["tri_colo"]))
message(sprintf("  ES3 -- tier 1+2 combinado:                %+.4f (SE %.4f)",
                g3, se(es3)["tri_colo"]))
message(sprintf("\n  Referencia (08_triple_interaccion.R, MT2, A_herding): -9.581** (SE 4.069)"))
message(if (all(c(g1, g2, g3) < 0)) {
  "  Los 3 signos coinciden con el resultado central (gamma < 0)."
} else {
  "  AL MENOS UN SIGNO NO COINCIDE con el resultado central -- revisar antes de profundizar la linea."
})


# -- 4. Tabla de resultados ----------------------------------------------------

coef_labels <- c(
  "r_t"              = "Shock MP (beta1)",
  "crisis_d"         = "Crisis (beta2)",
  "r_crisis"         = "r_t x Crisis (beta3)",
  "Post_Colo_it"     = "Post_Colo (b)",
  "Post_Colo_crisis" = "Post_Colo x Crisis (beta4)",
  "inter_colo"       = "r_t x Post_Colo (beta5)",
  "tri_colo"         = "r_t x Post_Colo x Crisis [gamma]"
)

tabla_es <- modelsummary(
  list(
    "ES1 -- Tier 1 (IND/ZAF/POL)" = es1,
    "ES2 -- Tier 2 (BRA/MEX)"     = es2,
    "ES3 -- Tier 1+2 combinado"   = es3
  ),
  coef_rename = coef_labels,
  stars       = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_map     = c("nobs", "r.squared"),
  output      = "gt"
) %>%
  tab_header(
    title    = "Chequeo de robustez: colocation/DMA regulatorio como tratamiento",
    subtitle = "r_t x Post_Colo_it x Crisis_t -- fuente independiente del BIS LBS"
  ) %>%
  tab_source_note(
    "SE clusterizados a pais. FE de pais en todos los modelos. Crisis = VIX>30.
     Convencion r_t: positivo = expansivo. Post_Colo_it = 1 desde el trimestre de
     habilitacion de colocation/DMA (fuente: cronologia regulatoria, ver docs/).
     Los 8 paises 'tier 0' (tratados con fecha propia, no clasificados tier 1/2)
     estan presentes en las 3 columnas como comparacion escalonada. Tier 3
     (China, Rusia, Chile, Colombia, Peru, Vietnam) excluido del panel por
     confound con liberalizacion de cuenta de capital. DISENO DE ADOPCION
     ESCALONADA, no tratado-vs-nunca-tratado -- gamma es un chequeo direccional
     de signo, no una estimacion causal insesgada (ver cabecera del script)."
  )

gtsave(tabla_es, file.path(FIGURES_DIR, "19_tabla_colocation_event_study.png"))
message("\nGuardada: reports/figures/19_tabla_colocation_event_study.png")


# -- 5. Timeline de adopcion (diagnostico visual) -----------------------------

timeline <- panel %>%
  distinct(iso3c, tier, treatment_quarter, date_confidence) %>%
  filter(!is.na(treatment_quarter)) %>%
  mutate(
    grupo = case_when(
      tier == 1 ~ "Tier 1 (limpio)",
      tier == 2 ~ "Tier 2 (segundo nivel)",
      tier == 0 ~ "Otros tratados (sin clasificar)"
    ),
    grupo = factor(grupo, levels = c("Tier 1 (limpio)", "Tier 2 (segundo nivel)",
                                      "Otros tratados (sin clasificar)"))
  ) %>%
  arrange(treatment_quarter) %>%
  mutate(iso3c = fct_reorder(iso3c, treatment_quarter))

p_timeline <- ggplot(timeline, aes(x = treatment_quarter, y = iso3c, color = grupo)) +
  geom_point(size = 3) +
  geom_segment(aes(x = treatment_quarter, xend = treatment_quarter,
                    y = iso3c, yend = iso3c), linewidth = 0) +
  scale_color_manual(values = c("Tier 1 (limpio)" = "#2166ac",
                                 "Tier 2 (segundo nivel)" = "#f4a582",
                                 "Otros tratados (sin clasificar)" = "gray60")) +
  labs(
    title    = "Adopcion escalonada de colocation/DMA -- 13 EME no confundidos",
    subtitle = "Fecha de habilitacion regulatoria/exchange (trimestre)",
    x        = NULL, y = NULL, color = NULL,
    caption  = "Excluidos del panel (confound con apertura de cuenta de capital): CHN, RUS, CHL, COL, PER, VNM."
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

ggsave(file.path(FIGURES_DIR, "19_colocation_timeline.png"),
       p_timeline, width = 9, height = 6, dpi = 150)
message("Guardada: reports/figures/19_colocation_timeline.png")


# -- 6. Consola: tabla resumida ------------------------------------------------

message("\n=== ES1-ES3 (etable) ===")
etable(es1, es2, es3, dict = coef_labels, fitstat = c("n", "r2"), tex = FALSE)


# =============================================================================
# SECCIONES 7-9: ROBUSTEZ SOLICITADA ANTES DE TOMAR EL RESULTADO EN SERIO
#
# Con N=2 (tier 2) a N=5 (tier 1+2) paises tratados, el pooled de las
# secciones 1-6 puede ser la historia de un solo pais, y G=10-13 clusters
# deja la asintotica cluster-robust CRV1 en terreno fragil (regla de dedo:
# G>=30-50 para confiar en ella, Cameron & Miller 2015). Estas tres
# secciones atacan eso directamente: (7) leave-one-out y point estimates
# individuales, (8) inferencia por permutacion (no depende de G->infinito),
# (9) event-study dinamico para pre-tendencias.
# =============================================================================

tier1_isos <- c("IND", "ZAF", "POL")
tier2_isos <- c("BRA", "MEX")


# -- 7. Leave-one-out y point estimates pais-por-pais -------------------------
# Cada corrida = UN pais tier-1/2 focal + el pool fijo de 8 paises tier-0
# (que tambien estan tratados en algun momento -- no son "nunca tratados",
# ver advertencia de identificacion en la cabecera). Si el signo de gamma
# depende de que pais focal se incluye, el resultado es la historia de un
# pais, no un efecto de colocation generalizable.

fit_tri_colo <- function(data, treated_isos) {
  d <- data %>% filter(tier == 0 | iso3c %in% treated_isos)
  m <- feols(
    Y ~ r_t + crisis_d + r_crisis +
      Post_Colo_it + Post_Colo_crisis + inter_colo + tri_colo | iso3c,
    data = d, cluster = ~iso3c, notes = FALSE
  )
  tibble(
    treated   = paste(treated_isos, collapse = "+"),
    n_treated = length(treated_isos),
    gamma     = unname(coef(m)["tri_colo"]),
    se        = unname(se(m)["tri_colo"]),
    n_obs     = nobs(m)
  )
}

# LOO ES1: sacar un pais a la vez de {IND, ZAF, POL}
loo_es1 <- map_dfr(tier1_isos, function(drop) {
  fit_tri_colo(panel, setdiff(tier1_isos, drop)) %>%
    mutate(spec = paste0("ES1 sin ", drop), .before = 1)
})

# Individual ES1: un solo pais tratado a la vez (mas estricto que LOO)
ind_es1 <- map_dfr(tier1_isos, function(only) {
  fit_tri_colo(panel, only) %>%
    mutate(spec = paste0("ES1 solo ", only), .before = 1)
})

# ES2 solo tiene 2 tratados -> LOO coincide con individual
ind_es2 <- map_dfr(tier2_isos, function(only) {
  fit_tri_colo(panel, only) %>%
    mutate(spec = paste0("ES2 solo ", only), .before = 1)
})

robustez_pais <- bind_rows(loo_es1, ind_es1, ind_es2)

message("\n=== SECCION 7: LEAVE-ONE-OUT Y POINT ESTIMATES PAIS-POR-PAIS ===")
print(robustez_pais, n = Inf)

n_neg <- sum(robustez_pais$gamma < 0)
message(sprintf("\n  %d de %d corridas individuales/LOO tienen gamma < 0.",
                n_neg, nrow(robustez_pais)))
if (n_neg < nrow(robustez_pais)) {
  message("  AL MENOS UNA corrida cambia de signo -- el pooled ES1/ES2 depende",
          " de la combinacion de paises, no es un efecto uniforme. Ver tabla.")
} else {
  message("  Las 8 corridas mantienen el signo -- no es la historia de un solo pais.")
}


# -- 8. Inferencia por permutacion (randomization inference) ------------------
# Reasigna aleatoriamente las fechas de tratamiento ENTRE los paises de cada
# muestra (preserva el conjunto exacto de fechas observadas, solo cambia que
# pais recibe cada fecha), recalcula Post_Colo_it y gamma, y compara el gamma
# observado contra la distribucion nula resultante. No depende de G->infinito
# -- es la alternativa que Cameron, Gelbach & Miller (2008) recomiendan para
# pocos clusters. p-value = fraccion de permutaciones con |gamma_perm| >= |gamma_obs|.

permute_gamma <- function(data, treated_isos, n_perm = 2000, seed = 20260802) {
  d0 <- data %>% filter(tier == 0 | iso3c %in% treated_isos)
  event_dates <- d0 %>% distinct(iso3c, treatment_quarter)

  gamma_obs <- fit_tri_colo(data, treated_isos)$gamma

  set.seed(seed)
  gamma_perm <- vapply(seq_len(n_perm), function(p) {
    shuffled <- event_dates %>%
      mutate(treatment_quarter_perm = sample(treatment_quarter))

    d_perm <- d0 %>%
      select(-treatment_quarter) %>%
      left_join(shuffled %>% select(iso3c, treatment_quarter_perm),
                by = "iso3c") %>%
      mutate(
        Post_Colo_it     = as.integer(date >= treatment_quarter_perm),
        Post_Colo_crisis = Post_Colo_it * crisis_d,
        inter_colo       = r_t * Post_Colo_it,
        tri_colo         = r_t * Post_Colo_it * crisis_d
      )

    m_perm <- tryCatch(
      feols(Y ~ r_t + crisis_d + r_crisis +
              Post_Colo_it + Post_Colo_crisis + inter_colo + tri_colo | iso3c,
            data = d_perm, notes = FALSE),
      error = function(e) NULL
    )
    if (is.null(m_perm)) NA_real_ else unname(coef(m_perm)["tri_colo"])
  }, numeric(1))

  gamma_perm <- gamma_perm[!is.na(gamma_perm)]
  list(
    gamma_obs = gamma_obs,
    n_valid   = length(gamma_perm),
    p_value   = mean(abs(gamma_perm) >= abs(gamma_obs)),
    gamma_perm = gamma_perm
  )
}

message("\n=== SECCION 8: INFERENCIA POR PERMUTACION (2000 reasignaciones) ===")
perm_es1 <- permute_gamma(panel, tier1_isos)
perm_es2 <- permute_gamma(panel, tier2_isos)
perm_es3 <- permute_gamma(panel, c(tier1_isos, tier2_isos))

for (nm in c("perm_es1", "perm_es2", "perm_es3")) {
  r <- get(nm)
  message(sprintf("  %s: gamma_obs = %+.3f | p-value permutacion = %.3f (n_valid=%d/2000)",
                  nm, r$gamma_obs, r$p_value, r$n_valid))
}
message("  Comparar contra p-values cluster-robust de la Seccion 3/tabla (ES1/ES2/ES3).")

# Guardar histogramas de la distribucion nula vs. gamma observado
png(file.path(FIGURES_DIR, "19_permutation_null.png"), width = 1000, height = 350, res = 110)
par(mfrow = c(1, 3))
for (nm in c("perm_es1", "perm_es2", "perm_es3")) {
  r <- get(nm)
  hist(r$gamma_perm, breaks = 40, col = "gray85", border = "white",
       main = toupper(nm), xlab = "gamma bajo reasignacion aleatoria")
  abline(v = r$gamma_obs, col = "firebrick", lwd = 2)
}
dev.off()
message("Guardada: reports/figures/19_permutation_null.png")


# -- 9. Event-study dinamico: pre-tendencias -----------------------------------
# Testea si el NIVEL de Y ya divergia antes del evento (no la respuesta a r_t).
# Ventana +-8 trimestres desde el tratamiento, bins en los extremos, periodo de
# referencia k=-1. FE de pais + FE de trimestre (aqui si, porque no se usa r_t
# como regresor comun -- es un chequeo sobre Y, no sobre la triple).
# MISMA salvedad de adopcion escalonada que el resto del script: los 8 paises
# tier-0 tambien tienen su propio evento, así que tambien pueden contaminar
# como "controles ya tratados" -- lectura cualitativa (¿los leads son ~0?),
# no un estimador de efecto insesgado.

build_event_study <- function(data, treated_isos, label) {
  d <- data %>%
    filter(tier == 0 | iso3c %in% treated_isos) %>%
    mutate(
      rel_q = 4 * (year(date) - year(treatment_quarter)) +
        (quarter(date) - quarter(treatment_quarter)),
      rel_q_bin = case_when(
        rel_q <= -9 ~ -9L,
        rel_q >=  9 ~  9L,
        TRUE        ~ as.integer(rel_q)
      )
    ) %>%
    filter(!is.na(rel_q_bin))

  m <- feols(Y ~ i(rel_q_bin, ref = -1) | iso3c + date,
             data = d, cluster = ~iso3c, notes = FALSE)

  png(file.path(FIGURES_DIR, paste0("19_pretrends_", label, ".png")),
      width = 900, height = 500, res = 120)
  iplot(m, main = paste0("Pre-tendencias -- ", label,
                          " (ref. t=-1, trimestres desde evento)"),
        xlab = "Trimestres desde colocation/DMA")
  dev.off()

  m
}

message("\n=== SECCION 9: EVENT-STUDY DINAMICO (PRE-TENDENCIAS) ===")
es_dyn_es1 <- build_event_study(panel, tier1_isos, "ES1")
es_dyn_es2 <- build_event_study(panel, tier2_isos, "ES2")

pre_coefs <- function(m) {
  cf <- coef(m); nm <- names(cf)
  pre_idx <- grepl("^rel_q_bin::-", nm)
  cf[pre_idx]
}
message("Coeficientes PRE-tratamiento ES1 (deberian ser ~0 si no hay pre-tendencia):")
print(round(pre_coefs(es_dyn_es1), 3))
message("Coeficientes PRE-tratamiento ES2 (deberian ser ~0 si no hay pre-tendencia):")
print(round(pre_coefs(es_dyn_es2), 3))
message("Guardadas: reports/figures/19_pretrends_ES1.png, 19_pretrends_ES2.png")
message("Inspeccionar visualmente -- si algun coeficiente pre-tratamiento es grande",
        " y significativo, el paralelismo de tendencias esta en duda.")


message("\n19_colocation_event_study.R completado.")
