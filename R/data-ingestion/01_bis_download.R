  # =============================================================================
  # 01_bis_download.R
  # Descarga BIS LBS (Locational Banking Statistics) — perspectiva contraparte
  #
  # Migración desde CBS: ahora captamos AMBOS lados del balance:
  #   - Assets (claims)  → proxy de inflows al país contraparte
  #   - Liabilities       → proxy de outflows del país contraparte
  #
  # Desglose sectoral: total, bancos, NBFI (non-bank financial institutions)
  # El sector NBFI incluye hedge funds, fondos de inversión, SPVs — donde
  # esperamos mayor presencia algorítmica.
  #
  # Fuente conceptual: Avdjiev et al. (2022) BIS WP 760 — construyen flujos
  # de capital trimestrales por sector a partir de la LBS.
  #
  # API: WS_LBS_D_PUB (dissemination)
  # Key structure (12 dimensiones):
  #   FREQ.L_MEASURE.L_POSITION.L_INSTR.L_DENOM.L_CURR_TYPE.
  #   L_PARENT_CTY.L_REP_BANK_TYPE.L_REP_CTY.L_CP_SECTOR.L_CP_COUNTRY.L_POS_TYPE
  #
  # Ejemplo:
  #   Q.S.C.A.TO1.A.5J.A.5A.A.AR.N
  #   = Trimestral, stock, claims, todos instrumentos, todas monedas, todas
  #     denominaciones, todos parents, todos tipos banco, todos reportantes,
  #     todos sectores, Argentina como contraparte, cross-border
  #
  # Input:  BIS SDMX REST API v2
  # Output: data/interim/lbs_panel_raw.csv
  #         data/interim/lbs_panel_clean.csv
  #         data/interim/lbs_global_delta.csv
  #         data/interim/lbs_coverage_report.csv
  # =============================================================================
  
  library(tidyverse)
  library(zoo)
  library(here)
  
  DATA_INTERIM <- here("data", "interim")
  dir.create(DATA_INTERIM, recursive = TRUE, showWarnings = FALSE)
  
  # ── Modo de testing ────────────────────────────────────────────────────────────
  # Cambiar a FALSE para correr el panel completo
  TEST_MODE    <- FALSE
  TEST_COUNTRY <- "BR"   # Brasil: buena cobertura LBS histórica
  
  # ── Configuración ─────────────────────────────────────────────────────────────
  
  LBS_BASE_URL   <- "https://stats.bis.org/api/v2/data/dataflow/BIS/WS_LBS_D_PUB/1.0"
  ROLLING_WINDOW <- 8
  MIN_OBS        <- 40
  API_SLEEP      <- 0.6   # segundos entre requests para no saturar
  
  # Breaks-in-series conocidos en la LBS
  BREAKS_BIS <- c(
    paste0(rep(1999:2001, each = 4), "-Q", 1:4),
    paste0(rep(2013:2016, each = 4), "-Q", 1:4)
  )
  
  # ── Países ────────────────────────────────────────────────────────────────────
  # Panel original Toledo (20 EMEs)
  # Para expandir: agregar filas acá (ver candidatos comentados abajo)
  
  COUNTRIES <- tribble(
    ~iso3c, ~iso2, ~group,
    # --- EMEs originales Toledo ---
    "ARG",  "AR",  "EME",
    "BRA",  "BR",  "EME",
    "CHL",  "CL",  "EME",
    "CHN",  "CN",  "EME",
    "COL",  "CO",  "EME",
    "CZE",  "CZ",  "EME",
    "HUN",  "HU",  "EME",
    "IDN",  "ID",  "EME",
    "IND",  "IN",  "EME",
    "KEN",  "KE",  "EME",
    "MEX",  "MX",  "EME",
    "MYS",  "MY",  "EME",
    "NGA",  "NG",  "EME",
    "PER",  "PE",  "EME",
    "POL",  "PL",  "EME",
    "RUS",  "RU",  "EME",
    "THA",  "TH",  "EME",
    "TUR",  "TR",  "EME",
    "VNM",  "VN",  "EME",
    "ZAF",  "ZA",  "EME",
    "BGR",  "BG",  "EME",   # Bulgaria — en panel Carrera et al.
    "ROU",  "RO",  "EME",   # Rumania — en panel Carrera et al.
    "CRI",  "CR",  "EME",   # Costa Rica — en panel Carrera et al.
    "HRV",  "HR",  "EME",   # Croacia — en panel Carrera et al.
    "PHL",  "PH",  "EME",   # Filipinas
    "EGY",  "EG",  "EME",   # Egipto
    "PAK",  "PK",  "EME",   # Pakistán
    "UKR",  "UA",  "EME",   # Ucrania
    "MAR",  "MA",  "EME",   # Marruecos
    "KOR",  "KR",  "ADV",   # Corea del Sur
  #  "ISR",  "IL",  "ADV",   # Israel
    "AUS",  "AU",  "ADV",   # Australia
  #  "NZL",  "NZ",  "ADV",   # Nueva Zelanda
  #  "NOR",  "NO",  "ADV",   # Noruega
    "SWE",  "SE",  "ADV",   # Suecia
    "DEU", "DE", "ADV", # Alemania
    "FRA", "FR", "ADV", # Francia
    "GBR", "GB", "ADV", # Gran Bretaña
    "JPN", "JP", "ADV", # Japón
    "CAN", "CA", "ADV", # Canada
    "CHE", "CH", "ADV", # Suiza
    "NLD", "NL", "ADV", # Holanda
  #  "SGP", "SG", "ADV", # Singapur
    "USA", "US", "ADV", # Estados Unidos
  )
  
  # ── Queries: combinaciones posición × sector ──────────────────────────────────
  # Cada combinación genera una llamada a la API por país
  # Total: 6 calls × n_países
  
  QUERIES <- tribble(
    ~pos_code, ~pos_label,    ~sector_code, ~sector_label,
    "C",       "assets",      "A",          "total",       # inflows, todos los sectores
    "L",       "liabilities", "A",          "total",       # outflows, todos los sectores
    "C",       "assets",      "B",          "banks",       # inflows bancarios
    "L",       "liabilities", "B",          "banks",       # outflows bancarios
    "C",       "assets",      "F",          "nbfi",        # inflows NBFI (mayor presencia algo)
    "L",       "liabilities", "F",          "nbfi"         # outflows NBFI
  )
  
  # ── Funciones ─────────────────────────────────────────────────────────────────
  
  build_lbs_key <- function(pos_code, sector_code, iso2) {
    # Key: Q.S.{position}.A.TO1.A.5J.A.5A.{sector}.{country}.N
    #
    # Desglose:
    #   Q     = trimestral
    #   S     = stock (amounts outstanding)
    #   {pos} = C (claims/assets) o L (liabilities)
    #   A     = todos los instrumentos
    #   TO1   = todas las monedas
    #   A     = domestic + foreign currency
    #   5J    = todos los parent countries
    #   A     = todos los tipos de banco reportante
    #   5A    = todos los países reportantes
    #   {sec} = sector de la contraparte
    #   {cty} = país contraparte
    #   N     = cross-border (no local)
    
    paste("Q", "S", pos_code, "A", "TO1", "A", "5J", "A", "5A",
          sector_code, iso2, "N", sep = ".")
  }
  
  fetch_lbs <- function(iso2, iso3c, pos_code, pos_label, sector_code, sector_label) {
    key <- build_lbs_key(pos_code, sector_code, iso2)
    url <- paste0(LBS_BASE_URL, "/", key, "?format=csv")
    
    tryCatch({
      df <- read.csv(url, stringsAsFactors = FALSE) %>%
        mutate(across(everything(), as.character)) %>%   # <-- esto
        mutate(
          iso3c    = iso3c,
          position = pos_label,
          sector   = sector_label
        )
      message("  OK: ", iso3c, " | ", pos_label, " | ", sector_label,
              " — ", nrow(df), " obs")
      Sys.sleep(API_SLEEP)
      return(df)
    }, error = function(e) {
      message("  FAIL: ", iso3c, " | ", pos_label, " | ", sector_label,
              " — ", conditionMessage(e))
      Sys.sleep(API_SLEEP)
      return(NULL)
    })
  }
  build_flow_features <- function(df) {
    df %>%
      arrange(iso3c, position, sector, TIME_PERIOD) %>%
      group_by(iso3c, position, sector) %>%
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
  
  n_calls <- nrow(COUNTRIES) * nrow(QUERIES)
  est_time <- round(n_calls * API_SLEEP / 60, 1)
  message("\n=== Descargando BIS LBS ===")
  message("Países: ", nrow(COUNTRIES), " | Queries por país: ", nrow(QUERIES),
          " | Total calls: ", n_calls, " | Tiempo estimado: ~", est_time, " min")
  
  # Generar todas las combinaciones país × query
  download_grid <- COUNTRIES %>%
    crossing(QUERIES)
  
  if (TEST_MODE) {
    download_grid <- download_grid %>% filter(iso2 == TEST_COUNTRY)
    message("⚠ TEST MODE activo — corriendo solo: ", TEST_COUNTRY)
  }
  
  # Ejecutar descargas
  raw_list <- pmap(download_grid, function(iso3c, iso2, group,
                                           pos_code, pos_label,
                                           sector_code, sector_label) {
    fetch_lbs(iso2, iso3c, pos_code, pos_label, sector_code, sector_label)
  })
  
  panel_raw <- bind_rows(Filter(Negate(is.null), raw_list))
  
  message("\nTotal filas descargadas: ", nrow(panel_raw))
  message("Países con data: ", n_distinct(panel_raw$iso3c))
  message("Combinaciones pos×sector: ",
          n_distinct(paste(panel_raw$position, panel_raw$sector)))
  
  write_csv(panel_raw, file.path(DATA_INTERIM, "lbs_panel_raw.csv"))
  
  # ── 2. Limpieza ───────────────────────────────────────────────────────────────
  
  panel_clean <- panel_raw %>%
    select(iso3c, position, sector, TIME_PERIOD, OBS_VALUE) %>%
    filter(!is.na(OBS_VALUE)) %>%
    mutate(
      OBS_VALUE   = as.numeric(OBS_VALUE),
      year        = as.integer(str_sub(TIME_PERIOD, 1, 4)),
      quarter     = as.integer(str_sub(TIME_PERIOD, 7, 7)),
      is_observed = TRUE
    ) %>%
    build_flow_features() %>%
    mutate(
      vol_rolling_adj = if_else(TIME_PERIOD %in% BREAKS_BIS, NA_real_, vol_rolling)
    )
  
  # ── 3. Expandir a frecuencia trimestral completa ──────────────────────────────
  
  grid_completo <- COUNTRIES %>%
    select(iso3c) %>%
    crossing(
      position = c("assets", "liabilities"),
      sector   = c("total", "banks", "nbfi"),
      year     = 2000:2024,
      quarter  = 1:4
    )
  
  panel_clean_full <- grid_completo %>%
    left_join(
      panel_clean %>%
        select(iso3c, position, sector, year, quarter,
               OBS_VALUE, delta_pct, vol_rolling, vol_rolling_adj, is_observed),
      by = c("iso3c", "position", "sector", "year", "quarter")
    ) %>%
    mutate(is_observed = replace_na(is_observed, FALSE))
  
  # ── 4. Flujo neto (inflow - outflow) para cada sector ─────────────────────────
  
  net_flows <- panel_clean %>%
    filter(sector == "total") %>%
    select(iso3c, year, quarter, position, OBS_VALUE, delta_pct) %>%
    pivot_wider(
      names_from  = position,
      values_from = c(OBS_VALUE, delta_pct),
      names_sep   = "_"
    ) %>%
    mutate(
      net_stock     = OBS_VALUE_assets - OBS_VALUE_liabilities,
      net_delta_pct = delta_pct_assets - delta_pct_liabilities
    )
  
  # ── 5. Movimiento global (benchmark para herding) ─────────────────────────────
  # Calculamos por separado para assets y liabilities
  
  global_delta <- panel_clean %>%
    filter(sector == "total") %>%
    group_by(year, quarter, position) %>%
    summarise(
      global_delta = mean(delta_pct, na.rm = TRUE),
      n_paises     = sum(!is.na(delta_pct)),
      .groups      = "drop"
    )
  
  # También un global neto
  global_delta_net <- net_flows %>%
    group_by(year, quarter) %>%
    summarise(
      global_net_delta = mean(net_delta_pct, na.rm = TRUE),
      n_paises         = sum(!is.na(net_delta_pct)),
      .groups          = "drop"
    )
  
  panel_clean_full <- panel_clean_full %>%
    left_join(global_delta, by = c("year", "quarter", "position"))
  
  # ── 6. Diagnóstico de cobertura ───────────────────────────────────────────────
  
  coverage <- panel_clean_full %>%
    group_by(iso3c, position, sector) %>%
    summarise(
      n_total      = n(),
      n_observado  = sum(is_observed, na.rm = TRUE),
      n_vol        = sum(!is.na(vol_rolling_adj)),
      primera_obs  = min(year[is_observed], na.rm = TRUE),
      ultima_obs   = max(year[is_observed], na.rm = TRUE),
      pct_obs      = round(n_observado / n_total * 100, 1),
      .groups      = "drop"
    ) %>%
    arrange(position, sector, desc(n_observado))
  
  message("\n=== Cobertura: total assets (inflows) ===")
  coverage %>%
    filter(position == "assets", sector == "total") %>%
    print(n = 25)
  
  message("\n=== Cobertura: total liabilities (outflows) ===")
  coverage %>%
    filter(position == "liabilities", sector == "total") %>%
    print(n = 25)
  
  message("\n=== Cobertura: NBFI assets (inflows algorítmicos) ===")
  coverage %>%
    filter(position == "assets", sector == "nbfi") %>%
    print(n = 25)
  
  # ── 7. Guardar ────────────────────────────────────────────────────────────────
  panel_clean_full <- panel_clean_full %>%
    left_join(COUNTRIES %>% select(iso3c, group), by = "iso3c")
  
  write_csv(panel_clean_full, file.path(DATA_INTERIM, "lbs_panel_clean.csv"))
  write_csv(global_delta,     file.path(DATA_INTERIM, "lbs_global_delta.csv"))
  write_csv(global_delta_net, file.path(DATA_INTERIM, "lbs_global_delta_net.csv"))
  write_csv(net_flows,        file.path(DATA_INTERIM, "lbs_net_flows.csv"))
  write_csv(coverage,         file.path(DATA_INTERIM, "lbs_coverage_report.csv"))
  
  message("\n=== Archivos guardados ===")
  message("  lbs_panel_raw.csv       — datos crudos de la API")
  message("  lbs_panel_clean.csv     — panel completo con features")
  message("  lbs_global_delta.csv    — benchmark global por posición")
  message("  lbs_global_delta_net.csv — benchmark global neto")
  message("  lbs_net_flows.csv       — flujos netos (assets - liabilities)")
  message("  lbs_coverage_report.csv — diagnóstico de cobertura")
  message("\n01_bis_download.R completado.")
