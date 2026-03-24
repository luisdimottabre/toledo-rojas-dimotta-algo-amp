# =============================================================================
# 02_merge_toledo_bis.R
# Merge del panel de Toledo con las proxies BIS
#
# Input:  data/interim/bis_panel_clean.csv
#         data/interim/bis_global_delta.csv
#         panel_trimestral.csv (datos de Toledo — fuera del repo)
# Output: data/processed/panel_master.csv
# =============================================================================

library(tidyverse)

HERE         <- rstudioapi::getActiveProject()
DATA_INTERIM <- file.path(HERE, "data", "interim")
DATA_PROC    <- file.path(HERE, "data", "processed")

# ── 1. Cargar datos ───────────────────────────────────────────────────────────

# Panel de Toledo (ajustá el path si es necesario)
toledo <- read_csv(
  "/home/chichot14/Documentos/Working paper Toledo-Rojas/panel_trimestral.csv",
  show_col_types = FALSE
)

bis_clean  <- read_csv(file.path(DATA_INTERIM, "bis_panel_clean.csv"),  show_col_types = FALSE)
global_delta <- read_csv(file.path(DATA_INTERIM, "bis_global_delta.csv"), show_col_types = FALSE)

# ── 2. Tabla de correspondencia ISO2 → ISO3 ───────────────────────────────────
# Solo los reporting countries del BIS que tienen contraparte en Toledo

iso_map <- tribble(
  ~iso2, ~iso3c,
  "AR",  "ARG",
  "AU",  "AUS",
  "AT",  "AUT",
  "BE",  "BEL",
  "BR",  "BRA",
  "CA",  "CAN",
  "CL",  "CHL",
  "CN",  "CHN",
  "CZ",  "CZE",
  "DE",  "DEU",
  "DK",  "DNK",
  "ES",  "ESP",
  "FI",  "FIN",
  "FR",  "FRA",
  "GB",  "GBR",
  "GR",  "GRC",
  "HK",  "HKG",
  "HU",  "HUN",
  "ID",  "IDN",
  "IE",  "IRL",
  "IN",  "IND",
  "IT",  "ITA",
  "JP",  "JPN",
  "KE",  "KEN",
  "KR",  "KOR",
  "LU",  "LUX",
  "MX",  "MEX",
  "MY",  "MYS",
  "NL",  "NLD",
  "NO",  "NOR",
  "PA",  "PAN",
  "PE",  "PER",
  "PL",  "POL",
  "PT",  "PRT",
  "RU",  "RUS",
  "SE",  "SWE",
  "SG",  "SGP",
  "TR",  "TUR",
  "TW",  "TWN",
  "US",  "USA",
  "VN",  "VNM",
  "ZA",  "ZAF"
)

# ── 3. Parsear TIME_PERIOD del BIS → year + quarter ───────────────────────────
# Formato BIS: "2000-Q1", "2000-Q2", etc.

bis_parsed <- bis_clean %>%
  mutate(
    year    = as.integer(str_sub(TIME_PERIOD, 1, 4)),
    quarter = as.integer(str_sub(TIME_PERIOD, 7, 7))
  ) %>%
  left_join(iso_map, by = c("country" = "iso2")) %>%
  filter(!is.na(iso3c))   # descartar países BIS sin match en Toledo

# ── 4. Diagnóstico de solapamiento ───────────────────────────────────────────

paises_toledo <- unique(toledo$iso3c)
paises_bis    <- unique(bis_parsed$iso3c)
paises_comunes <- intersect(paises_toledo, paises_bis)

message("Países en Toledo:          ", length(paises_toledo))
message("Países en BIS (mapeados):  ", length(paises_bis))
message("Países en común (merge):   ", length(paises_comunes))
message("En Toledo pero no en BIS:  ", 
        paste(setdiff(paises_toledo, paises_bis), collapse = ", "))
message("En BIS pero no en Toledo:  ", 
        paste(setdiff(paises_bis, paises_toledo), collapse = ", "))

# ── 5. Seleccionar columnas BIS para el merge ─────────────────────────────────

bis_to_merge <- bis_parsed %>%
  select(
    iso3c, year, quarter,
    bis_stock       = OBS_VALUE,     # stock de préstamos transfronterizos
    bis_delta       = delta,         # cambio absoluto trimestral
    bis_delta_pct   = delta_pct,     # cambio porcentual trimestral
    bis_vol_rolling = vol_rolling,   # volatilidad rolling 8Q (proxy A_speed)
    bis_vol_adj     = vol_rolling_adj, # vol ajustada por quiebres BIS
    bis_global_delta = global_delta  # movimiento global (para herding)
  )

# ── 6. Merge principal ────────────────────────────────────────────────────────

panel_master <- toledo %>%
  left_join(bis_to_merge, by = c("iso3c", "year", "quarter"))

message("\nDimensiones panel_master: ", nrow(panel_master), " × ", ncol(panel_master))
message("Obs con bis_vol_rolling: ", sum(!is.na(panel_master$bis_vol_rolling)))
message("Obs con bis_delta_pct:   ", sum(!is.na(panel_master$bis_delta_pct)))

# ── 7. Cobertura del merge por país ──────────────────────────────────────────

cobertura_merge <- panel_master %>%
  group_by(iso3c) %>%
  summarise(
    n_total       = n(),
    n_bis_stock   = sum(!is.na(bis_stock)),
    n_bis_vol     = sum(!is.na(bis_vol_rolling)),
    pct_cobertura = round(n_bis_stock / n_total * 100, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(pct_cobertura))

message("\n=== Cobertura BIS por país en el panel master ===")
print(cobertura_merge, n = 25)

# ── 8. Guardar ────────────────────────────────────────────────────────────────

write_csv(panel_master, file.path(DATA_PROC, "panel_master.csv"))
write_csv(cobertura_merge, file.path(DATA_INTERIM, "merge_coverage_report.csv"))

message("\nGuardado: data/processed/panel_master.csv")
message("02_merge_toledo_bis.R completado.")