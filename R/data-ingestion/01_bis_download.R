# =============================================================================
# 01_bis_download.R
# Descarga BIS CBS desde perspectiva de CONTRAPARTE (países receptores)
# Iteramos sobre los 20 países de Toledo como L_CP_COUNTRY
#
# Input:  BIS API (WS_CBS_PUB) — aggregate reporting countries (5A)
# Output: data/interim/bis_panel_raw.csv
#         data/interim/bis_panel_clean.csv  
#         data/interim/bis_global_delta.csv
#         data/interim/bis_coverage_report.csv
# =============================================================================

library(tidyverse)
library(zoo)

HERE         <- rstudioapi::getActiveProject()
DATA_INTERIM <- file.path(HERE, "data", "interim")

BIS_BASE_URL  <- "https://stats.bis.org/api/v2/data/dataflow/BIS/WS_CBS_PUB/1.0"
ROLLING_WINDOW <- 8
MIN_OBS        <- 40   # reducido porque la serie es semestral en período temprano

BREAKS_BIS <- c(
  paste0(rep(1999:2001, each = 4), "-Q", 1:4),
  paste0(rep(2013:2016, each = 4), "-Q", 1:4)
)

# Países de Toledo con su código ISO2 para la query BIS
TOLEDO_COUNTRIES <- tribble(
  ~iso3c, ~iso2,
  "ARG",  "AR",
  "BRA",  "BR",
  "CHL",  "CL",
  "CHN",  "CN",
  "COL",  "CO",
  "CZE",  "CZ",
  "HUN",  "HU",
  "IDN",  "ID",
  "IND",  "IN",
  "KEN",  "KE",
  "MEX",  "MX",
  "MYS",  "MY",
  "NGA",  "NG",
  "PER",  "PE",
  "POL",  "PL",
  "RUS",  "RU",
  "THA",  "TH",
  "TUR",  "TR",
  "VNM",  "VN",
  "ZAF",  "ZA"
)

# ── Funciones ─────────────────────────────────────────────────────────────────

fetch_bis_counterpart <- function(iso2, iso3c) {
  # Q.S.5A.4B.F.C.A.A.TO1.A.{iso2} → flujos recibidos por el país
  url <- paste0(BIS_BASE_URL, "/Q.S.5A.4B.F.C.A.A.TO1.A.", iso2, "?format=csv")
  tryCatch({
    df <- read.csv(url) %>%
      mutate(iso3c = iso3c)
    message("  OK: ", iso3c, " (", iso2, ") — ", nrow(df), " obs")
    Sys.sleep(0.4)
    return(df)
  }, error = function(e) {
    message("  FAIL: ", iso3c, " — ", conditionMessage(e))
    return(NULL)
  })
}

build_flow_features <- function(df) {
  df %>%
    arrange(iso3c, TIME_PERIOD) %>%
    group_by(iso3c) %>%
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

message("\n=== Descargando BIS CBS (", nrow(TOLEDO_COUNTRIES), " países como contraparte) ===")

raw_list <- pmap(TOLEDO_COUNTRIES, function(iso3c, iso2) {
  fetch_bis_counterpart(iso2, iso3c)
})

panel_raw <- bind_rows(Filter(Negate(is.null), raw_list))

message("\nTotal filas descargadas: ", nrow(panel_raw))
message("Países con data: ", n_distinct(panel_raw$iso3c))

write_csv(panel_raw, file.path(DATA_INTERIM, "bis_panel_raw.csv"))

# ── 2. Limpieza ───────────────────────────────────────────────────────────────

panel_clean <- panel_raw %>%
  select(iso3c, TIME_PERIOD, OBS_VALUE) %>%
  filter(!is.na(OBS_VALUE)) %>%
  mutate(
    OBS_VALUE   = as.numeric(OBS_VALUE),
    # Parsear year y quarter directamente acá
    year        = as.integer(str_sub(TIME_PERIOD, 1, 4)),
    quarter     = as.integer(str_sub(TIME_PERIOD, 7, 7)),
    # Flag de frecuencia: TRUE si el dato es observado (no interpolado)
    is_observed = TRUE
  ) %>%
  build_flow_features() %>%
  mutate(
    vol_rolling_adj = if_else(TIME_PERIOD %in% BREAKS_BIS, NA_real_, vol_rolling)
  )

# ── 3. Expandir a frecuencia trimestral completa ──────────────────────────────
# Los datos tempranos son semestrales (Q2 y Q4 únicamente).
# Creamos el grid completo y marcamos los trimestres sin observación directa.

grid_completo <- TOLEDO_COUNTRIES %>%
  select(iso3c) %>%
  crossing(
    year    = 2000:2024,
    quarter = 1:4
  )

panel_clean_full <- grid_completo %>%
  left_join(
    panel_clean %>% select(iso3c, year, quarter, OBS_VALUE, delta_pct,
                           vol_rolling, vol_rolling_adj, is_observed),
    by = c("iso3c", "year", "quarter")
  ) %>%
  mutate(is_observed = replace_na(is_observed, FALSE))

# ── 4. Movimiento global (benchmark herding) ──────────────────────────────────

global_delta <- panel_clean %>%
  group_by(year, quarter) %>%
  summarise(
    global_delta    = mean(delta_pct, na.rm = TRUE),
    n_paises        = sum(!is.na(delta_pct)),
    .groups = "drop"
  )

panel_clean_full <- panel_clean_full %>%
  left_join(global_delta, by = c("year", "quarter"))

# ── 5. Diagnóstico ────────────────────────────────────────────────────────────

coverage <- panel_clean_full %>%
  group_by(iso3c) %>%
  summarise(
    n_total      = n(),
    n_observado  = sum(is_observed, na.rm = TRUE),
    n_vol        = sum(!is.na(vol_rolling_adj)),
    primera_obs  = min(year[is_observed], na.rm = TRUE),
    ultima_obs   = max(year[is_observed],  na.rm = TRUE),
    pct_obs      = round(n_observado / n_total * 100, 1),
    .groups      = "drop"
  ) %>%
  arrange(desc(n_observado))

message("\n=== Cobertura por país ===")
print(coverage, n = 20)

# ── 6. Guardar ────────────────────────────────────────────────────────────────

write_csv(panel_clean_full, file.path(DATA_INTERIM, "bis_panel_clean.csv"))
write_csv(global_delta,     file.path(DATA_INTERIM, "bis_global_delta.csv"))
write_csv(coverage,         file.path(DATA_INTERIM, "bis_coverage_report.csv"))

message("\n01_bis_download.R completado.")
