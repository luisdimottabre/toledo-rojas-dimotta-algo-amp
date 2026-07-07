# =============================================================================
# 5a_fomc_events.R
# Construye cot_fomc_events.csv: tabla de eventos FOMC con deltas de
# posicionamiento de Leveraged Funds en MSCI EM y futuros de moneda EM.
#
# QUÉ HACE ESTE SCRIPT
# --------------------
# Para cada reunión del FOMC (124 eventos, 2011-2026):
#   pre  = última observación semanal CON fecha <= d_fomc
#   post = primera observación semanal CON fecha  > d_fomc
#   delta = post - pre  (normalizado por SD o por OI)
#
# Esto se calcula para cuatro instrumentos:
#   - MSCI EM INDEX #244042 (ICE): delta_msci  (requiere cot_msci_em_weekly.csv)
#   - Brazilian Real  (BRL):       delta_brl
#   - Mexican Peso   (MXN):        delta_mxn   (los tres desde ofr_currency_futures_weekly.csv)
#   - South African Rand (ZAR):    delta_zar
#
# El shock r_t se asigna desde el panel maestro (frecuencia trimestral).
# ADVERTENCIA: el panel tiene UN r_t por trimestre. Si hay múltiples FOMCs
# en el mismo trimestre (lo más frecuente), todos reciben el mismo r_t.
# Esto es una aproximación. Para el shock exacto por reunión se necesita
# el archivo MP1 del USMPD a frecuencia de evento — si está disponible en
# data/external/, agregar al paso 5.
#
# Convención de signos
# --------------------
# r_t = -r_t_hf → positivo = expansivo. Idéntica a 05/08/15/16.
# delta > 0 = LF compraron el instrumento post-FOMC (bullish EM).
# delta < 0 = LF vendieron (salida de EM).
# Predicción del canal herding: r_t < 0 (contractivo) → delta < 0.
#
# Inputs
# ------
#   data/external/cot_msci_em_weekly.csv       (de cot_01_herding.py, opcional)
#   data/external/ofr_currency_futures_weekly.csv (de 16_ofr_currency_futures.R)
#   data/processed/panel_master_proxies_ext.csv   (para r_t trimestral)
#
# Output
# ------
#   data/external/cot_fomc_events.csv
# =============================================================================

library(tidyverse)
library(lubridate)
library(here)

DATA_PROC <- here("data", "processed")
DATA_EXT  <- here("data", "external")

# ── 1. Fechas canónicas del FOMC (124 eventos, 2011-2026) ────────────────────
# Fecha = día del comunicado (2° día de reunión, o día único para emergencias).
# Fuente: Federal Reserve, FOMC Historical Materials.
# Emergencias 2020: 2020-03-03 (-50bp) y 2020-03-15 (-100bp).

FOMC_DATES <- as.Date(c(
  # 2011
  "2011-01-26","2011-03-15","2011-04-27","2011-06-22","2011-08-09",
  "2011-09-21","2011-11-02","2011-12-13",
  # 2012
  "2012-01-25","2012-03-13","2012-04-25","2012-06-20","2012-08-01",
  "2012-09-13","2012-10-24","2012-12-12",
  # 2013
  "2013-01-30","2013-03-20","2013-05-01","2013-06-19","2013-07-31",
  "2013-09-18","2013-10-30","2013-12-18",
  # 2014
  "2014-01-29","2014-03-19","2014-04-30","2014-06-18","2014-07-30",
  "2014-09-17","2014-10-29","2014-12-17",
  # 2015
  "2015-01-28","2015-03-18","2015-04-29","2015-06-17","2015-07-29",
  "2015-09-17","2015-10-28","2015-12-16",
  # 2016
  "2016-01-27","2016-03-16","2016-04-27","2016-06-15","2016-07-27",
  "2016-09-21","2016-11-02","2016-12-14",
  # 2017
  "2017-02-01","2017-03-15","2017-05-03","2017-06-14","2017-07-26",
  "2017-09-20","2017-11-01","2017-12-13",
  # 2018
  "2018-01-31","2018-03-21","2018-05-02","2018-06-13","2018-08-01",
  "2018-09-26","2018-11-08","2018-12-19",
  # 2019
  "2019-01-30","2019-03-20","2019-05-01","2019-06-19","2019-07-31",
  "2019-09-18","2019-10-30","2019-12-11",
  # 2020 (incluye emergencias 03-03 y 03-15)
  "2020-01-29","2020-03-03","2020-03-15","2020-04-29","2020-06-10",
  "2020-07-29","2020-09-16","2020-11-05","2020-12-16",
  # 2021
  "2021-01-27","2021-03-17","2021-04-28","2021-06-16","2021-07-28",
  "2021-09-22","2021-11-03","2021-12-15",
  # 2022
  "2022-01-26","2022-03-16","2022-05-04","2022-06-15","2022-07-27",
  "2022-09-21","2022-11-02","2022-12-14",
  # 2023
  "2023-02-01","2023-03-22","2023-05-03","2023-06-14","2023-07-26",
  "2023-09-20","2023-11-01","2023-12-13",
  # 2024
  "2024-01-31","2024-03-20","2024-05-01","2024-06-12","2024-07-31",
  "2024-09-18","2024-11-07","2024-12-18",
  # 2025
  "2025-01-29","2025-03-19","2025-05-07","2025-06-18","2025-07-30",
  "2025-09-17","2025-10-29","2025-12-10",
  # 2026 (hasta Jun-2026)
  "2026-01-29","2026-03-19","2026-05-07"
))

stopifnot(length(FOMC_DATES) == 124L)
message("FOMC dates: ", length(FOMC_DATES), " eventos (",
        min(FOMC_DATES), " a ", max(FOMC_DATES), ")")

# ── 2. Función: calcular ventana pre/post para una serie semanal ──────────────
# Toma un tibble con columnas (date, value) y devuelve un tibble con
# (fomc_date, pre_date, post_date, gap_pre_d, gap_post_d, pre_val, post_val, delta)

build_event_windows <- function(weekly_tbl, value_col, fomc_dates) {
  # weekly_tbl debe tener columnas: date, {{value_col}}
  # Filtramos NAs antes de buscar pre/post
  wk <- weekly_tbl |>
    rename(val = {{ value_col }}) |>
    filter(!is.na(val)) |>
    arrange(date)
  
  map_dfr(fomc_dates, function(d) {
    pre  <- wk |> filter(date <= d) |> slice_tail(n = 1)
    post <- wk |> filter(date  > d) |> slice_head(n = 1)
    
    if (nrow(pre) == 0 || nrow(post) == 0) return(NULL)
    
    tibble(
      fomc_date   = d,
      pre_date    = pre$date,
      post_date   = post$date,
      gap_pre_d   = as.integer(d - pre$date),
      gap_post_d  = as.integer(post$date - d),
      pre_val     = pre$val,
      post_val    = post$val,
      delta       = post$val - pre$val
    )
  })
}

# ── 3. Cargar series semanales ────────────────────────────────────────────────

# ── 3a. MSCI EM (opcional — requiere haber corrido cot_01_herding.py) ─────────
msci_path <- file.path(DATA_EXT, "cot_msci_em_weekly.csv")
has_msci  <- file.exists(msci_path)

if (has_msci) {
  msci_weekly <- read_csv(msci_path, show_col_types = FALSE) |>
    mutate(
      date         = as.Date(date),
      lev_net_norm = as.numeric(Lev_Money_net) /
        as.numeric(oi)   # normalizado por OI (fracción)
    ) |>
    select(date, lev_net_norm) |>
    filter(!is.na(lev_net_norm))
  message("MSCI EM semanal cargado: ", nrow(msci_weekly), " semanas")
} else {
  message("ADVERTENCIA: cot_msci_em_weekly.csv no encontrado. ",
          "Corriendo cot_01_herding.py primero o ignorar delta_msci en el output.")
}

# ── 3b. Futuros de moneda (OFR) ───────────────────────────────────────────────
ofr_path <- file.path(DATA_EXT, "ofr_currency_futures_weekly.csv")
stopifnot(file.exists(ofr_path))

ofr_weekly <- read_csv(ofr_path, show_col_types = FALSE) |>
  mutate(date = as.Date(date)) |>
  select(date, iso3c, lev_net_norm)

message("OFR currency futures cargado: ", nrow(ofr_weekly), " filas (",
        n_distinct(ofr_weekly$iso3c), " monedas)")

# ── 4. Calcular deltas por instrumento ────────────────────────────────────────
message("Calculando ventanas FOMC...")

# MSCI EM
if (has_msci) {
  events_msci <- build_event_windows(msci_weekly, lev_net_norm, FOMC_DATES) |>
    rename(pre_msci = pre_val, post_msci = post_val, delta_msci = delta,
           gap_pre_msci = gap_pre_d, gap_post_msci = gap_post_d) |>
    select(fomc_date, pre_date, post_date,
           gap_pre_msci, gap_post_msci, delta_msci)
}

# Monedas (BRL, MXN, ZAR) — una tabla por moneda, luego pivot a columnas
events_fx <- map_dfr(
  c("BRL", "MXN", "ZAR"),
  function(iso) {
    wk <- ofr_weekly |> filter(iso3c == iso)
    if (nrow(wk) == 0) return(NULL)
    build_event_windows(wk, lev_net_norm, FOMC_DATES) |>
      mutate(iso3c = iso)
  }
) |>
  select(fomc_date, iso3c, delta) |>
  pivot_wider(names_from = iso3c, values_from = delta,
              names_prefix = "delta_")

# ── 5. Asignar shock trimestral desde el panel ────────────────────────────────
# El panel tiene r_t_hf a frecuencia trimestral (primer día del trimestre).
# Asignamos a cada FOMC el r_t del trimestre en que cae.
# NOTA: si hay datos del USMPD a nivel de evento, reemplazar este bloque.

panel_shock <- read_csv(
  file.path(DATA_PROC, "panel_master_proxies_ext.csv"),
  show_col_types = FALSE
) |>
  distinct(date, r_t_hf) |>
  filter(!is.na(r_t_hf)) |>
  mutate(
    r_t        = -r_t_hf,
    shock_type = if_else(r_t > 0, "Expansivo", "Contractivo"),
    quarter    = floor_date(date, "quarter")   # primer día del trimestre
  ) |>
  select(quarter, r_t_hf, r_t, shock_type)

# Asignar el quarter a cada FOMC date
fomc_tbl <- tibble(fomc_date = FOMC_DATES) |>
  mutate(
    quarter    = floor_date(fomc_date, "quarter"),
    quarter_lbl = paste0(year(fomc_date), "Q",
                         quarter(fomc_date))           # ej. "2020Q1"
  ) |>
  left_join(panel_shock, by = "quarter") |>
  select(fomc_date, quarter_lbl, r_t_hf, r_t, shock_type)

message("FOMCs con r_t asignado: ",
        sum(!is.na(fomc_tbl$r_t)), " de ", nrow(fomc_tbl))

# ── 6. Unir todo en una tabla de eventos ─────────────────────────────────────
events <- fomc_tbl |>
  left_join(events_fx, by = "fomc_date")

if (has_msci) {
  events <- events |>
    left_join(events_msci, by = "fomc_date")
}

# Diagnóstico rápido
message("\n=== COBERTURA DE EVENTOS ===")
events |>
  summarise(
    n_total      = n(),
    n_con_shock  = sum(!is.na(r_t)),
    n_brl        = sum(!is.na(delta_BRL)),
    n_mxn        = sum(!is.na(delta_MXN)),
    n_zar        = sum(!is.na(delta_ZAR)),
    n_msci       = if ("delta_msci" %in% names(events))
      sum(!is.na(delta_msci)) else NA_integer_
  ) |>
  print()

message("\nGap pre-FOMC (días, mediana por moneda):")
map_chr(c("BRL","MXN","ZAR"), function(iso) {
  wk <- ofr_weekly |> filter(iso3c == iso)
  ev <- build_event_windows(wk, lev_net_norm, FOMC_DATES)
  sprintf("  %s: pre=%d días, post=%d días",
          iso,
          median(ev$gap_pre_d,  na.rm = TRUE),
          median(ev$gap_post_d, na.rm = TRUE))
}) |> cat(sep = "\n")

# ── 7. Guardar ────────────────────────────────────────────────────────────────
out_path <- file.path(DATA_EXT, "cot_fomc_events.csv")
write_csv(events, out_path)
message("\nGuardado: ", out_path, "  (", nrow(events), " filas × ",
        ncol(events), " columnas)")
message("Columnas: ", paste(names(events), collapse = ", "))
message("\n5a_fomc_events.R completado.")
message("Siguiente paso: re-correr 5b_ofr_currency_futures.R (usará Opción A).")