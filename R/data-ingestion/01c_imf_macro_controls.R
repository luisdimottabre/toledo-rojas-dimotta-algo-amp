# =============================================================================
# 01c_imf_macro_controls.R
# Pipeline Layer: Data Ingestion — Controles macro para panel completo
#
# MOTIVACIÓN:
#   El panel original (Toledo) tiene gdp_growth y ca_gdp como valores ANUALES
#   repetidos en los 4 trimestres. Para consistencia con el nuevo Y_it trimestral
#   (01c), se re-descarga desde IMF WEO para todos los países del panel.
#   WEO es anual por naturaleza — el valor se repite en los 4 Q del año,
#   lo que es metodológicamente correcto para estas variables de "estado".
#
# VARIABLES DESCARGADAS (IMF WEO, todos los países):
#   gdp_growth  → NGDP_RPCH  (Real GDP, % change)
#   ca_gdp      → BCA_NGDPD  (Current account balance, % of GDP) — ya calculado
#   debt_gdp    → GGXWDG_NGDP (Gross government debt, % of GDP)
#
# PAÍSES: 20 EMEs + 10 AEs = 30 países (excluye KEN y SGP sin cobertura BOP)
#
# NOTA WEO: IMF.RES no soporta filtros de tiempo → se descarga serie completa
#   y se filtra en R. No es un error, es comportamiento conocido de esta agencia.
#
# OUTPUT:
#   data/raw/imf_weo_controls_raw.csv
#   data/processed/imf_macro_controls_quarterly.csv  ← bind_rows()-ready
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

# Panel completo sin KEN y SGP (sin cobertura BOP en 01c)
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

START_YEAR <- 2000L
END_YEAR   <- 2024L

# Indicadores WEO a descargar
WEO_SERIES <- tribble(
  ~indicator, ~label,          ~description,
  "NGDP_RPCH",  "gdp_growth",  "Real GDP growth (% change)",
  "BCA_NGDPD",  "ca_gdp",      "Current account balance (% of GDP)",
  "GGXWDG_NGDP","debt_gdp",    "Gross government debt (% of GDP)"
)

DIR_RAW       <- here("data", "raw")
DIR_PROCESSED <- here("data", "processed")
dir.create(DIR_RAW,       showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_PROCESSED, showWarnings = FALSE, recursive = TRUE)


# =============================================================================
# 1. FUNCIÓN DE DESCARGA WEO
# =============================================================================

#' Descarga un indicador WEO para todos los países en un solo llamado.
#' ⚠ WEO (IMF.RES) ignora start/end → filtramos en R.
#'
#' @param indicator  Código WEO (ej. "NGDP_RPCH")
#' @param label      Nombre de columna en el output
#' @param countries  Vector ISO3
#' @return tibble [iso3c, year, {label}] o NULL

fetch_weo_all <- function(indicator, label, countries) {
  
  df <- tryCatch(
    suppressWarnings(
      imf_get(
        dataflow_id = "WEO",
        dimensions  = list(
          COUNTRY   = countries,
          INDICATOR = indicator,
          FREQUENCY = "A"
        ),
        progress = FALSE
      )
    ),
    error = function(e) {
      message(glue("  [WARN] WEO/{indicator}: {e$message}"))
      NULL
    }
  )
  
  if (is.null(df) || nrow(df) == 0) {
    message(glue("  [INFO] Sin datos: WEO/{indicator}"))
    return(NULL)
  }
  
  df |>
    transmute(
      iso3c = COUNTRY,
      year  = as.integer(TIME_PERIOD),
      value = suppressWarnings(as.numeric(OBS_VALUE))
    ) |>
    filter(
      year >= START_YEAR,
      year <= END_YEAR,
      iso3c %in% countries,
      !is.na(value)
    ) |>
    rename(!!label := value)
}


#' Expande serie anual a trimestral repitiendo el valor en los 4 Q.
#' Correcto para variables de "estado" (GDP growth, CA/GDP, deuda).
#'
#' @param df      tibble con [iso3c, year, {value_col}]
#' @param value_col  nombre de la columna a expandir
#' @return tibble [iso3c, year, quarter, date, {value_col}]

annual_to_quarterly <- function(df, value_col) {
  df |>
    crossing(quarter = 1:4) |>
    mutate(
      date = lubridate::make_date(year, (quarter - 1L) * 3L + 1L, 1L)
    ) |>
    select(iso3c, year, quarter, date, all_of(value_col)) |>
    arrange(iso3c, year, quarter)
}


# =============================================================================
# 2. DESCARGA
# =============================================================================

message("=================================================================")
message(" 01c_imf_macro_controls.R — WEO Controls para panel completo     ")
message("=================================================================")
message(glue("Países  : {length(ALL_COUNTRIES)} ({length(EME_COUNTRIES)} EME + {length(AE_COUNTRIES)} AE)"))
message(glue("Series  : {nrow(WEO_SERIES)}  ({paste(WEO_SERIES$label, collapse=', ')})"))
message(glue("Período : {START_YEAR} → {END_YEAR}\n"))

weo_results <- list()

for (i in seq_len(nrow(WEO_SERIES))) {
  spec <- WEO_SERIES[i, ]
  message(glue("[{i}/{nrow(WEO_SERIES)}] WEO/{spec$indicator} → {spec$label}"))
  Sys.sleep(0.5)
  
  res <- fetch_weo_all(spec$indicator, spec$label, ALL_COUNTRIES)
  
  if (!is.null(res)) {
    n_ctry <- n_distinct(res$iso3c)
    message(glue("  ✓ {nrow(res)} obs | {n_ctry}/{length(ALL_COUNTRIES)} países"))
    
    # Avisar países sin datos
    missing <- setdiff(ALL_COUNTRIES, unique(res$iso3c))
    if (length(missing) > 0)
      message(glue("  ⚠ Sin datos: {paste(missing, collapse=', ')}"))
    
    weo_results[[spec$label]] <- res
  }
}

# Guardar raw (long format con las 3 series apiladas)
df_raw <- weo_results |>
  imap(~ mutate(.x, variable = .y)) |>
  bind_rows()

write_csv(df_raw, here(DIR_RAW, "imf_weo_controls_raw.csv"))
message(glue("\n✓ Raw guardado: {nrow(df_raw)} obs"))


# =============================================================================
# 3. PROCESAMIENTO: expandir a trimestral y construir panel wide
# =============================================================================

message("\n── Expandiendo anual → trimestral (repeat) ──")

df_quarterly_list <- map(
  WEO_SERIES$label,
  function(lbl) {
    if (!lbl %in% names(weo_results)) return(NULL)
    annual_to_quarterly(weo_results[[lbl]], lbl)
  }
)

# Merge de las 3 series por iso3c/year/quarter
df_processed <- df_quarterly_list[[1]]

for (j in seq(2, length(df_quarterly_list))) {
  if (!is.null(df_quarterly_list[[j]])) {
    df_processed <- df_processed |>
      full_join(
        df_quarterly_list[[j]] |> select(iso3c, year, quarter, all_of(WEO_SERIES$label[j])),
        by = c("iso3c", "year", "quarter")
      )
  }
}

df_processed <- df_processed |>
  left_join(country_meta, by = "iso3c") |>
  arrange(iso3c, year, quarter) |>
  select(iso3c, country_name, country_group, year, quarter, date,
         gdp_growth, ca_gdp, debt_gdp)


# =============================================================================
# 4. DIAGNÓSTICO
# =============================================================================

message("\n=== Cobertura por variable y país ===\n")

df_processed |>
  group_by(iso3c, country_group) |>
  summarise(
    n_obs        = n(),
    na_gdp       = round(mean(is.na(gdp_growth)) * 100, 1),
    na_ca        = round(mean(is.na(ca_gdp)) * 100, 1),
    na_debt      = round(mean(is.na(debt_gdp)) * 100, 1),
    .groups      = "drop"
  ) |>
  arrange(country_group, na_gdp) |>
  print(n = 40)

# Resumen de cobertura por grupo
message("\n=== Resumen por grupo ===\n")
df_processed |>
  group_by(country_group) |>
  summarise(
    n_paises     = n_distinct(iso3c),
    n_obs        = n(),
    na_gdp_pct   = round(mean(is.na(gdp_growth)) * 100, 1),
    na_ca_pct    = round(mean(is.na(ca_gdp)) * 100, 1),
    na_debt_pct  = round(mean(is.na(debt_gdp)) * 100, 1),
    .groups      = "drop"
  ) |>
  print()


# =============================================================================
# 5. EXPORT
# =============================================================================

proc_path <- here(DIR_PROCESSED, "imf_macro_controls_quarterly.csv")
write_csv(df_processed, proc_path)

message(glue("\n✓ Guardado: {proc_path}"))
message(glue("  {nrow(df_processed)} filas × {ncol(df_processed)} columnas"))
message(glue("  Países: {n_distinct(df_processed$iso3c)} | Período: {START_YEAR}Q1 → {END_YEAR}Q4"))

message("\n=================================================================")
message(" OUTPUTS LISTOS PARA MERGE (02b_merge_ae_panel.R):               ")
message("   imf_equity_quarterly.csv     → portfolio_equity_usd_q (Y_it)  ")
message("   imf_macro_controls_quarterly → gdp_growth, ca_gdp, debt_gdp   ")
message("   panel_trimestral.csv         → proxies BIS + shocks r_t        ")
message("=================================================================\n")