# =============================================================================
# 01_bis_download.R
# Descarga y limpieza inicial de BIS Consolidated Banking Statistics (CBS)
# Proxy de flujos algorítmicos transfronterizos — Panel reporting countries
#
# Input:  BIS API (WS_CBS_PUB)
# Output: data/interim/bis_panel_raw.csv
#         data/interim/bis_panel_clean.csv
#         data/interim/bis_coverage_report.csv
#         data/interim/bis_global_delta.csv
# =============================================================================

library(tidyverse)
library(zoo)

# ── Configuración ─────────────────────────────────────────────────────────────
# Requiere tener el .Rproj en la raíz (que ya tenemos)
HERE <- rstudioapi::getActiveProject()
DATA_INTERIM <- file.path(HERE, "data", "interim")

BIS_BASE_URL <- "https://stats.bis.org/api/v2/data/dataflow/BIS/WS_CBS_PUB/1.0"
SERIES_SUFFIX <- ".F.C.A.A.TO1.A.5J?format=csv"
ROLLING_WINDOW <- 8   # trimestres (~2 años)
MIN_OBS        <- 80  # ~20 años de historia mínima

# Quiebres estructurales conocidos en BIS CBS (reclasificaciones contables)
BREAKS_BIS <- c(
  paste0(rep(1999:2001, each = 4), "-Q", 1:4),
  paste0(rep(2013:2016, each = 4), "-Q", 1:4)
)

# Reporting countries con su parámetro bt (balance-sheet type)
# 4B = immediate counterparty basis | 4R = residency basis (fallback)
REPORTING_COUNTRIES <- tribble(
  ~iso2, ~bt,
  "AT",  "4B", "AU",  "4B", "BE",  "4B", "BR",  "4B",
  "CA",  "4B", "CH",  "4B", "CL",  "4B", "DE",  "4B",
  "DK",  "4B", "ES",  "4B", "FI",  "4B", "FR",  "4B",
  "GB",  "4B", "GR",  "4B", "HK",  "4B", "IE",  "4B",
  "IN",  "4B", "IT",  "4B", "JP",  "4B", "KR",  "4B",
  "LU",  "4R", "MX",  "4B", "MY",  "4B", "NL",  "4B",
  "NO",  "4B", "PA",  "4B", "PT",  "4B", "SE",  "4B",
  "SG",  "4B", "TR",  "4B", "TW",  "4B", "US",  "4B"
)

# ── Funciones ─────────────────────────────────────────────────────────────────

#' Descarga la serie CBS de un país desde la API del BIS
#' @param iso2 Código ISO2 del reporting country
#' @param bt   Balance-sheet type ("4B" o "4R")
#' @return data.frame con la serie cruda, o NULL si falla
fetch_bis_country <- function(iso2, bt) {
  url <- paste0(BIS_BASE_URL, "/Q.S.", iso2, ".", bt, SERIES_SUFFIX)
  tryCatch({
    df <- read.csv(url)
    message("  OK: ", iso2, " (", bt, ") — ", nrow(df), " obs")
    Sys.sleep(0.4)   # respetar rate limit del BIS
    return(df)
  }, error = function(e) {
    message("  FAIL: ", iso2, " — ", conditionMessage(e))
    return(NULL)
  })
}

#' Calcula delta_pct y vol_rolling sobre una serie de stocks
#' @param df data.frame con columnas country, TIME_PERIOD, OBS_VALUE
#' @return df con columnas delta, delta_pct, vol_rolling añadidas
build_flow_features <- function(df) {
  df %>%
    arrange(country, TIME_PERIOD) %>%
    group_by(country) %>%
    mutate(
      delta       = OBS_VALUE - lag(OBS_VALUE),
      delta_pct   = delta / lag(OBS_VALUE),
      vol_rolling = zoo::rollapply(
        delta_pct, width = ROLLING_WINDOW,
        FUN = sd, fill = NA, align = "right", na.rm = TRUE
      )
    ) %>%
    ungroup()
}

# ── 1. Descarga ───────────────────────────────────────────────────────────────

message("\n=== Descargando BIS CBS (", nrow(REPORTING_COUNTRIES), " países) ===")

raw_list <- pmap(REPORTING_COUNTRIES, function(iso2, bt) {
  fetch_bis_country(iso2, bt)
})

panel_raw <- bind_rows(Filter(Negate(is.null), raw_list))

message("\nTotal filas descargadas: ", nrow(panel_raw))
message("Países con data: ", n_distinct(panel_raw$L_REP_CTY))

write_csv(panel_raw, file.path(DATA_INTERIM, "bis_panel_raw.csv"))
message("Guardado: bis_panel_raw.csv")

# ── 2. Limpieza y construcción de features ────────────────────────────────────

panel_clean <- panel_raw %>%
  select(country = L_REP_CTY, TIME_PERIOD, OBS_VALUE) %>%
  filter(!is.na(OBS_VALUE)) %>%
  mutate(OBS_VALUE = as.numeric(OBS_VALUE)) %>%
  build_flow_features()

# Movimiento global trimestral (benchmark para herding)
global_delta <- panel_clean %>%
  group_by(TIME_PERIOD) %>%
  summarise(global_delta = mean(delta_pct, na.rm = TRUE), .groups = "drop")

panel_clean <- panel_clean %>%
  left_join(global_delta, by = "TIME_PERIOD") %>%
  # Enmascarar vol_rolling en períodos con quiebres estructurales BIS
  mutate(
    vol_rolling_adj = if_else(TIME_PERIOD %in% BREAKS_BIS, NA_real_, vol_rolling)
  )

# ── 3. Diagnóstico de cobertura ───────────────────────────────────────────────

coverage <- panel_clean %>%
  group_by(country) %>%
  summarise(
    n_total      = n(),
    n_delta      = sum(!is.na(delta_pct)),
    n_vol        = sum(!is.na(vol_rolling_adj)),
    primera_obs  = min(TIME_PERIOD),
    ultima_obs   = max(TIME_PERIOD),
    .groups      = "drop"
  ) %>%
  arrange(desc(n_delta))

message("\n=== Cobertura por país ===")
print(coverage, n = 35)

paises_ok <- coverage %>%
  filter(n_delta >= MIN_OBS) %>%
  pull(country)

message("\nPaíses que superan filtro mínimo (", MIN_OBS, " obs): ", length(paises_ok))
message(paste(paises_ok, collapse = ", "))

# ── 4. Guardar ────────────────────────────────────────────────────────────────

write_csv(panel_clean,   file.path(DATA_INTERIM, "bis_panel_clean.csv"))
write_csv(global_delta,  file.path(DATA_INTERIM, "bis_global_delta.csv"))
write_csv(coverage,      file.path(DATA_INTERIM, "bis_coverage_report.csv"))

message("\nGuardados en data/interim/:")
message("  bis_panel_clean.csv")
message("  bis_global_delta.csv")
message("  bis_coverage_report.csv")
message("\n01_bis_download.R completado.")
