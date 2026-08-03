# =============================================================================
# ESTADO: CERRADO (2026-08-02) -- senal direccional NO significativa bajo
# permutacion. NO profundizar esta linea sin datos/diseno nuevos.
#
# Este script alimenta 19_colocation_event_study.R. Ahi el gamma de la triple
# interaccion (r_t x Post_Colo_it x Crisis_t) da signo negativo consistente en
# 8/8 corridas leave-one-out/individuales por pais, PERO no se distingue de
# cero bajo inferencia por permutacion (p=0.35-0.48 en las 3 especificaciones;
# ver cabecera de 19_colocation_event_study.R para el detalle). Los p-values
# cluster-robust marginales reportados inicialmente estaban inflados por el
# problema de pocos clusters (G=10-13). Veredicto: senal direccional, no
# significativa -- mencionar como footnote de robustez, no profundizar.
# =============================================================================

# =============================================================================
# F_colocation_treatment.R
# Construye Post_Colo_it: dummy de tratamiento basado en fechas de habilitacion
# regulatoria/exchange de colocation-DMA, fuente INDEPENDIENTE del BIS LBS.
#
# Extension de 02b_merge_panel_extended.R / 03_build_proxies.R.
# NO modifica scripts existentes (regla de inmutabilidad del pipeline).
# NO esta en 00_master.R -- es exploratorio, como D_confounding_analysis.R /
# E_triple_confounding.R.
#
# QUE APORTA ESTE SCRIPT
# ----------------------
# A_speed y A_herding son proxies CONTINUAS derivadas de estadisticas
# bancarias BIS -- construidas por el propio pipeline. Post_Colo_it es un
# dummy escalonado (staggered adoption) basado en fechas de eventos
# regulatorios/de exchange documentadas externamente (ver
# docs/"Regulatory Enablement of Colocation, DMA and Algorithmic_HFT Access
# in 19 Emerging Markets...".md). Sirve como chequeo de robustez de
# identificacion: si el patron de amplificacion del canal algoritmico
# aparece tambien con una fuente de variacion que no depende de como se
# construyeron A_speed/A_herding, la evidencia es mas dificil de atacar
# como artefacto de la proxy.
#
# TRATAMIENTO: "generacion colocation" (no DMA), siguiendo la Recomendacion
# #4 del documento de cronologia -- es la generacion mas ligada al mecanismo
# de amplificacion HFT que le interesa al paper. Donde el documento solo
# reporta una fecha de DMA que habilita colocation explicitamente (Malasia,
# Tailandia), se usa esa fecha como proxy de la generacion colocation.
#
# TIERS (definidos en colocation_dma_events.csv, tomados de la cronologia):
#   1 = "limpio": evento datado con precision, sin liberalizacion de cuenta
#       de capital coincidente (+-2T). India, Sudafrica, Polonia.
#   2 = "segundo nivel": evento datado, confound parcial/incierto. Brasil,
#       Mexico.
#   3 = EXCLUIDO: evento bundled con liberalizacion de cuenta de capital, o
#       direccionalmente restrictivo (China, Rusia, Chile, Colombia, Peru,
#       Vietnam). Se dropean del panel enteramente -- ni tratados ni
#       controles, porque su "no tratamiento" tambien esta confundido.
#   0 = "otros tratados": tienen su propio evento de colocation/DMA pero el
#       documento no los clasifica tier-1/2 (Turquia, Malasia, Tailandia,
#       Indonesia, Nigeria, Rep. Checa, Hungria, Argentina). Quedan en el
#       panel como comparacion escalonada -- NO se los codifica como
#       "nunca tratados", porque no lo son.
#
# ADVERTENCIA DE IDENTIFICACION (leer antes de interpretar 19_*)
# ---------------------------------------------------------------
# No existe un grupo "nunca tratado" limpio dentro de este panel: los 19
# EME terminan adoptando alguna forma de DMA/colocation para 2025. Este es
# un diseno de adopcion escalonada (staggered), no tratado-vs-nunca-tratado.
# TWFE con adopcion escalonada puede tener pesos negativos (Goodman-Bacon
# 2021) cuando se compara contra unidades ya tratadas. Con N tan chico de
# paises tier-1 (3) y tier-2 (2), el objetivo de 19_colocation_event_study.R
# es ver si el SIGNO del patron se sostiene, no estimar un efecto causal
# insesgado -- tratar como chequeo direccional, no como resultado principal.
#
# CONVENCION DE SIGNOS
# --------------------
# Post_Colo_it no tiene convencion de signo propia (es 0/1). Se combina con
# r_t = -r_t_hf (positivo = expansivo, ver 08_triple_interaccion.R) en el
# script de estimacion, DESPUES de fijar el signo de r_t.
#
# Input:  data/processed/panel_master_proxies.csv  (producido por 02b/03,
#         parte del RAP)
#         data/raw/colocation_dma_events.csv       (codificado a mano desde
#         la cronologia regulatoria -- dato crudo, como shocks_fed_jk_t.csv)
# Output: data/interim/panel_colocation_treatment.csv
# =============================================================================

library(tidyverse)
library(lubridate)
library(here)

DATA_PROC <- here("data", "processed")
DATA_RAW  <- here("data", "raw")
DATA_INT  <- here("data", "interim")


# -- 1. Cargar inputs ---------------------------------------------------------
# Verificacion de procedencia (regla RAP): panel_master_proxies.csv es
# producido por 02b/03. colocation_dma_events.csv es dato crudo codificado a
# mano desde una fuente externa (igual estatus que shocks_fed_jk_t.csv).

panel_path  <- file.path(DATA_PROC, "panel_master_proxies.csv")
events_path <- file.path(DATA_RAW,  "colocation_dma_events.csv")

stopifnot(file.exists(panel_path), file.exists(events_path))

events <- read_csv(events_path, show_col_types = FALSE) %>%
  mutate(
    treatment_date = as.Date(treatment_date),
    # Redondear al inicio de trimestre para que coincida con `date` del panel
    # (primer dia del trimestre) -- evita descartar el trimestre del evento.
    treatment_quarter = floor_date(treatment_date, "quarter")
  )

message("Eventos cargados: ", nrow(events), " paises")
message("  Tier 1 (limpio):        ", sum(events$tier == 1))
message("  Tier 2 (segundo nivel): ", sum(events$tier == 2))
message("  Tier 0 (otros tratados):", sum(events$tier == 0))
message("  Tier 3 (excluido):      ", sum(events$tier == 3))


# -- 2. Merge con el panel maestro --------------------------------------------
# Muestra base: SOLO EMEs (regla del pipeline). Tier 3 se excluye del panel
# COMPLETO -- no participan como tratados ni como controles, porque su
# "no tratamiento" tambien esta confundido con apertura de cuenta de capital
# (o, en el caso de China, es un evento restrictivo, no de apertura).

panel <- read_csv(panel_path, show_col_types = FALSE) %>%
  filter(country_group == "EME") %>%
  left_join(
    events %>% select(iso3c, tier, confound_flag, date_confidence,
                       treatment_quarter),
    by = "iso3c"
  )

n_pre_exclusion <- n_distinct(panel$iso3c)

panel_treat <- panel %>%
  filter(tier != 3) %>%
  mutate(
    Post_Colo_it = as.integer(date >= treatment_quarter)
  )

message("\n=== PANEL DE TRATAMIENTO (post-exclusion tier 3) ===")
message("Paises antes de excluir tier 3: ", n_pre_exclusion)
message("Paises despues de excluir tier 3: ", n_distinct(panel_treat$iso3c))
message("Excluidos (confundidos): ",
        paste(sort(unique(panel$iso3c[panel$tier == 3])), collapse = ", "))

cobertura_tier <- panel_treat %>%
  distinct(iso3c, tier) %>%
  arrange(tier, iso3c)
message("\nComposicion por tier:")
print(cobertura_tier, n = Inf)

adopcion <- panel_treat %>%
  filter(!is.na(treatment_quarter)) %>%
  distinct(iso3c, tier, treatment_quarter, date_confidence) %>%
  arrange(treatment_quarter)
message("\nFechas de adopcion (orden cronologico):")
print(adopcion, n = Inf)


# -- 3. Guardar output ---------------------------------------------------------

dir.create(DATA_INT, showWarnings = FALSE, recursive = TRUE)
write_csv(panel_treat, file.path(DATA_INT, "panel_colocation_treatment.csv"))
message("\nGuardado: data/interim/panel_colocation_treatment.csv")
message("Obs: ", nrow(panel_treat), " | Paises: ", n_distinct(panel_treat$iso3c))

message("\nF_colocation_treatment.R completado.")
