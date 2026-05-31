# =============================================================================
# 01b_imf_equity.R
# Pipeline Layer: Data Ingestion — Actualización de portfolio_equity_usd
#
# MOTIVACIÓN:
#   panel_trimestral.csv (Toledo) tiene portfolio_equity_usd como TOTAL ANUAL
#   repetido en los 4 trimestres de cada año. Esto comprime toda la variación
#   a frecuencia anual, impidiendo que el shock trimestral r_t identifique
#   efectos intra-anuales. Con datos trimestrales reales:
#     - La variable dependiente varía dentro del año
#     - Los efectos fijos trimestrales capturan estacionalidad real
#     - Las elasticidades con respecto a r_t × A_speed son más precisas
#
# QUÉ HACE:
#   1. Descarga flujos de portfolio equity trimestrales del IMF BOP para
#      todos los países del panel (20 EMEs + 12 AEs = 32 países)
#   2. Auto-detecta el mejor indicador disponible por país (P_F51 > P_F5)
#   3. Reporta cobertura y países con gaps
#
# OUTPUT:
#   data/raw/imf_equity_quarterly_raw.csv      — datos crudos por país
#   data/processed/imf_equity_quarterly.csv    — panel limpio, listo para merge
#
# SIGUIENTE PASO (en 02_merge o 02b):
#   Usar imf_equity_quarterly.csv para REEMPLAZAR portfolio_equity_usd en
#   el panel master antes de la estimación.
#
# Autores: Toledo, Montes Rojas, DiMotta
# =============================================================================

library(here)
library(tidyverse)
library(imfapi)
library(glue)
library(countrycode)
library(lubridate)

# =============================================================================
# 0. PARÁMETROS
# =============================================================================

# Todos los países del panel — EMEs originales + AEs nuevos
EME_COUNTRIES <- c(
  "ARG", "BRA", "CHL", "CHN", "COL", "CZE", "HUN", "IDN",
  "IND", "MEX", "MYS", "NGA", "PER", "POL", "RUS",
  "THA", "TUR", "VNM", "ZAF"
  # KEN excluido: sin cobertura IMF BOP
)

AE_COUNTRIES <- c(
  "AUS", "CAN", "CHE", "DEU", "FRA", "GBR",
  "JPN", "KOR", "NLD", "SWE", "USA"
  # SGP excluido: sin cobertura IMF BOP
)

ALL_COUNTRIES <- c(EME_COUNTRIES, AE_COUNTRIES)

country_meta <- tibble(iso3c = ALL_COUNTRIES) |>
  mutate(
    country_group = if_else(iso3c %in% EME_COUNTRIES, "EME", "AE"),
    country_name  = countrycode(iso3c, "iso3c", "country.name")
  )

START_PERIOD <- "2000-Q1"
END_PERIOD   <- "2024-Q4"

# Orden de preferencia de indicadores
# P_F51 = Portfolio investment, Equity (puro)
# P_F5  = Portfolio investment, Equity + Investment Fund Shares (más amplio)
# L_NIL_T = Liabilities (inflows al país = lo que queremos)
#
# NOTA: P_F5 tiene prioridad sobre P_F51 para maximizar cobertura histórica.
# Algunos países (USA, JPN) tienen P_F51 solo desde ~2007-2011 (adopción BPM6
# granular) pero P_F5 disponible desde 2000. Usar P_F5 consistentemente
# elimina el gap y la heterogeneidad de indicador dentro del país.
# Para países donde investment fund shares son marginal (mayoría de EMEs),
# P_F5 ≈ P_F51 en la práctica.
INDICATOR_PRIORITY <- tribble(
  ~INDICATOR, ~BOP_ACCOUNTING_ENTRY, ~label,
  "P_F5",     "L_NIL_T",             "equity_inflows",   # prioridad 1: máx cobertura
  "P_F51",    "L_NIL_T",             "equity_puro_inflows",
  "P_F5",     "L_T",                 "equity_inflows_lt",
  "P_F51",    "L_T",                 "equity_puro_lt"
)

DIR_RAW       <- here("data", "raw")
DIR_PROCESSED <- here("data", "processed")
dir.create(DIR_RAW,       showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_PROCESSED, showWarnings = FALSE, recursive = TRUE)


# =============================================================================
# 1. FUNCIÓN: detectar mejor indicador disponible para un país
# =============================================================================

#' Escanea BOP para un país y retorna el mejor indicador P_F5* disponible.
#' Verifica cobertura desde START_PERIOD para evitar seleccionar indicadores
#' con gaps históricos (ej. P_F51 para USA solo desde 2007).
#'
#' @param iso3c  Código ISO3 del país
#' @return named list: list(indicator, entry, label, t_start) o NULL

detect_best_indicator <- function(iso3c) {
  
  # Escanear en la ventana completa para detectar qué hay disponible
  # Usar dos ventanas: una reciente (para detección rápida) y una histórica
  df_scan_recent <- tryCatch(
    imf_get(
      dataflow_id  = "BOP",
      dimensions   = list(COUNTRY = iso3c, FREQUENCY = "Q"),
      start_period = "2010-Q1",
      end_period   = "2015-Q4",
      progress     = FALSE
    ),
    error = function(e) NULL
  )
  
  if (is.null(df_scan_recent) || nrow(df_scan_recent) == 0) return(NULL)
  
  # Combinaciones con datos no-cero en ventana reciente
  available_recent <- df_scan_recent |>
    filter(str_detect(INDICATOR, "^P_F5")) |>
    mutate(v = suppressWarnings(as.numeric(OBS_VALUE))) |>
    filter(!is.na(v), v != 0) |>
    distinct(INDICATOR, BOP_ACCOUNTING_ENTRY)
  
  if (nrow(available_recent) == 0) return(NULL)
  
  # Para cada candidato en orden de prioridad, verificar cobertura histórica
  candidates <- INDICATOR_PRIORITY |>
    semi_join(available_recent, by = c("INDICATOR", "BOP_ACCOUNTING_ENTRY"))
  
  if (nrow(candidates) == 0) return(NULL)
  
  # Verificar cobertura histórica: ¿tiene datos en los primeros 4 años?
  # Si el candidato prioritario no cubre desde START_PERIOD, bajar al siguiente
  for (i in seq_len(nrow(candidates))) {
    cand <- candidates[i, ]
    
    df_hist <- tryCatch(
      imf_get(
        dataflow_id  = "BOP",
        dimensions   = list(
          COUNTRY              = iso3c,
          INDICATOR            = cand$INDICATOR,
          BOP_ACCOUNTING_ENTRY = cand$BOP_ACCOUNTING_ENTRY,
          FREQUENCY            = "Q"
        ),
        start_period = START_PERIOD,
        end_period   = "2003-Q4",   # ventana de verificación histórica
        progress     = FALSE
      ),
      error = function(e) NULL
    )
    
    has_history <- !is.null(df_hist) && nrow(df_hist) > 0 &&
      any(suppressWarnings(as.numeric(df_hist$OBS_VALUE)) != 0,
          na.rm = TRUE)
    
    if (has_history) {
      return(list(
        indicator  = cand$INDICATOR,
        entry      = cand$BOP_ACCOUNTING_ENTRY,
        label      = cand$label,
        has_history = TRUE
      ))
    }
    
    Sys.sleep(0.2)   # pausa entre verificaciones históricas
  }
  
  # Si ningún candidato cubre desde 2000, usar el prioritario con advertencia
  best <- candidates[1, ]
  list(
    indicator   = best$INDICATOR,
    entry       = best$BOP_ACCOUNTING_ENTRY,
    label       = best$label,
    has_history = FALSE   # ← flag: serie arranca después de START_PERIOD
  )
}


# =============================================================================
# 2. FASE 1: DETECCIÓN DE INDICADORES POR PAÍS (un scan por país)
# =============================================================================

message("=================================================================")
message(" 01c_imf_equity_update.R — Portfolio Equity Trimestral (IMF BOP) ")
message("=================================================================")
message(glue("Total países: {length(ALL_COUNTRIES)} ({length(EME_COUNTRIES)} EME + {length(AE_COUNTRIES)} AE)"))
message(glue("Período     : {START_PERIOD} → {END_PERIOD}\n"))

message("── FASE 1: detectando indicadores disponibles por país ──\n")

indicator_map <- list()
scan_results  <- tibble()

for (ctry in ALL_COUNTRIES) {
  group <- if (ctry %in% EME_COUNTRIES) "EME" else "AE"
  message(glue("  Escaneando {ctry} [{group}]..."), appendLF = FALSE)
  Sys.sleep(0.4)
  
  best <- detect_best_indicator(ctry)
  
  if (!is.null(best)) {
    indicator_map[[ctry]] <- best
    history_flag <- if (isTRUE(best$has_history)) "✓ cubre 2000" else "⚠ sin historia pre-2007"
    message(glue(" → {best$indicator}/{best$entry} [{history_flag}]"))
    scan_results <- bind_rows(
      scan_results,
      tibble(iso3c = ctry, group = group,
             indicator = best$indicator, entry = best$entry,
             label = best$label, has_history = best$has_history,
             status = "ok")
    )
  } else {
    message(" → SIN COBERTURA en IMF BOP")
    scan_results <- bind_rows(
      scan_results,
      tibble(iso3c = ctry, group = group,
             indicator = NA, entry = NA,
             label = NA, has_history = FALSE, status = "no_data")
    )
  }
}

# Resumen del scan
message("\n── Resumen de cobertura por indicador ──")
scan_results |>
  count(group, indicator, entry, status) |>
  arrange(group, status, indicator) |>
  print(n = 20)

sin_datos <- scan_results |> filter(status == "no_data")
if (nrow(sin_datos) > 0) {
  message(glue("\n⚠ Países SIN cobertura ({nrow(sin_datos)}): ",
               "{paste(sin_datos$iso3c, collapse=', ')}"))
  message("  Estos países mantendrán el valor original del panel (annual-repeated)")
  message("  hasta encontrar fuente alternativa.\n")
}

sin_historia <- scan_results |> filter(status == "ok", !has_history)
if (nrow(sin_historia) > 0) {
  message(glue("⚠ Países con cobertura PARCIAL (no llegan a {START_PERIOD}):"))
  message(glue("  {paste(sin_historia$iso3c, collapse=', ')}"))
  message("  Series arrancan después de 2000 — se descargan desde primer dato disponible.\n")
}


# =============================================================================
# 3. FASE 2: DESCARGA COMPLETA POR PAÍS
# =============================================================================

message("\n── FASE 2: descargando series completas ──\n")

download_results <- list()
n_ok <- 0L; n_fail <- 0L

for (ctry in names(indicator_map)) {
  spec <- indicator_map[[ctry]]
  message(glue("  [{n_ok+n_fail+1L}/{length(indicator_map)}] {ctry}: ",
               "{spec$indicator}/{spec$entry}"), appendLF = FALSE)
  Sys.sleep(0.5)
  
  df <- tryCatch(
    imf_get(
      dataflow_id  = "BOP",
      dimensions   = list(
        COUNTRY              = ctry,
        INDICATOR            = spec$indicator,
        BOP_ACCOUNTING_ENTRY = spec$entry,
        FREQUENCY            = "Q"
      ),
      start_period = START_PERIOD,
      end_period   = END_PERIOD,
      progress     = FALSE
    ),
    error = function(e) {
      message(glue(" [WARN: {e$message}]"))
      NULL
    }
  )
  
  if (!is.null(df) && nrow(df) > 0) {
    df_clean <- df |>
      transmute(
        iso3c     = ctry,
        period    = TIME_PERIOD,
        indicator_used = spec$indicator,
        entry_used     = spec$entry,
        portfolio_equity_usd_q = suppressWarnings(as.numeric(OBS_VALUE))
      ) |>
      mutate(
        date    = lubridate::yq(period),
        year    = lubridate::year(date),
        quarter = lubridate::quarter(date)
      ) |>
      filter(!is.na(portfolio_equity_usd_q))
    
    n_nonzero <- sum(df_clean$portfolio_equity_usd_q != 0)
    message(glue(" ✓ {nrow(df_clean)} obs ({n_nonzero} no-cero)"))
    download_results[[ctry]] <- df_clean
    n_ok <- n_ok + 1L
  } else {
    message(" ✗ sin datos en serie completa")
    n_fail <- n_fail + 1L
  }
}

df_raw_all <- bind_rows(download_results)
message(glue("\n✓ Descarga completada: {n_ok} países OK | {n_fail} fallos"))
message(glue("  Total obs: {nrow(df_raw_all)}"))

write_csv(df_raw_all, here(DIR_RAW, "imf_equity_quarterly_raw.csv"))
message(glue("✓ Raw guardado: data/raw/imf_equity_quarterly_raw.csv"))


# =============================================================================
# 4. PROCESAMIENTO Y DIAGNÓSTICO
# =============================================================================

df_processed <- df_raw_all |>
  left_join(country_meta, by = "iso3c") |>
  select(iso3c, country_name, country_group, year, quarter, date,
         portfolio_equity_usd_q,    # nombre distinto para evitar confusión en merge
         indicator_used, entry_used) |>
  arrange(iso3c, year, quarter)

# Cobertura por país
message("\n=== Cobertura final ===\n")
coverage <- df_processed |>
  group_by(iso3c, country_name, country_group, indicator_used) |>
  summarise(
    n_obs       = n(),
    n_nonzero   = sum(portfolio_equity_usd_q != 0, na.rm = TRUE),
    pct_nonzero = round(n_nonzero / n_obs * 100, 1),
    t_start     = min(date, na.rm = TRUE),
    t_end       = max(date, na.rm = TRUE),
    .groups     = "drop"
  ) |>
  arrange(country_group, pct_nonzero)

print(coverage, n = 40)

# Países con cobertura insuficiente (<50% no-cero)
baja_cobertura <- coverage |> filter(pct_nonzero < 50)
if (nrow(baja_cobertura) > 0) {
  message("\n⚠ Países con <50% observaciones no-cero:")
  print(baja_cobertura |> select(iso3c, country_group, pct_nonzero))
  message("  Considerar usar valor original del panel para estos países")
  message("  o complementar con fuente alternativa (WB FDI data, nacional)")
}

# ── Indicadores usados por grupo ──────────────────────────────────────────
message("\n=== Indicadores utilizados ===")
df_processed |>
  count(country_group, indicator_used, entry_used) |>
  arrange(country_group, indicator_used) |>
  print()


# =============================================================================
# 5. EXPORT
# =============================================================================

proc_path <- here(DIR_PROCESSED, "imf_equity_quarterly.csv")
write_csv(df_processed, proc_path)

message(glue("\n✓ Guardado: {proc_path}"))
message(glue("  {nrow(df_processed)} filas × {ncol(df_processed)} columnas"))
message(glue("  Países cubiertos: {n_distinct(df_processed$iso3c)}/{length(ALL_COUNTRIES)}"))

message("\n=================================================================")
message(" PRÓXIMO PASO: merge en 02_merge_toledo_bis.R (o 02b)            ")
message("  Reemplazar portfolio_equity_usd con portfolio_equity_usd_q     ")
message("  Para países sin cobertura IMF: mantener valor original del panel")
message("  Documentar el cambio en el data appendix del paper             ")
message("=================================================================\n")