# =============================================================================
# 02b_merge_panel_extended.R
# Pipeline Layer: Merge — Panel extendido (30 países, Y_it trimestral real)
#
# POSICIÓN EN EL PIPELINE:
#   Corre DESPUÉS de 02_merge_toledo_bis.R y ANTES de 03_build_proxies.R
#   Toma panel_master.csv (20 EMEs, base Toledo) y lo transforma en
#   panel_master_extended.csv (30 países, Y_it y controles actualizados)
#
#   00_master.R:
#     source("02_merge_toledo_bis.R")    ← no se toca, sigue igual
#     source("02b_merge_panel_extended.R") ← nuevo, corre después
#     source("03_build_proxies.R")        ← lee panel_master_extended.csv
#
# QUÉ HACE:
#   1. Lee panel_master.csv (Toledo + BIS, 20 EMEs, Y_it annual-repeated)
#   2. Reemplaza portfolio_equity_usd con Y_it trimestral real (IMF BOP)
#   3. Reemplaza gdp_growth, ca_gdp, debt_gdp con WEO actualizado
#   4. Agrega 11 AEs (Y_it + controles; BIS proxies se agregan en 03)
#   5. Excluye KEN (sin cobertura IMF BOP → sin Y_it)
#   6. Diagnósticos y export
#
# CONVENCIONES:
#   - panel_master.csv:          20 EMEs (Toledo base, inmutable por 02)
#   - panel_master_extended.csv: 30 países (19 EME + 11 AE), output de este script
#   - 03_build_proxies.R debe leer panel_master_extended.csv en lugar de panel_master.csv
#
# VARIABLES REEMPLAZADAS vs. MANTENIDAS:
#   Reemplazadas (de Toledo annual-repeated → IMF trimestral/WEO actualizado):
#     portfolio_equity_usd → portfolio_equity_usd_q  (01b, IMF BOP trimestral)
#     gdp_growth           → gdp_growth              (01c, WEO anual repetido)
#     ca_gdp               → ca_gdp                  (01c, WEO BCA_NGDPD)
#     debt_gdp             (nueva) → debt_gdp        (01c, WEO GGXWDG_NGDP)
#   Mantenidas del pipeline Toledo/BIS:
#     bis_stock, bis_delta_pct, bis_vol_rolling, bis_vol_adj (de 02)
#     bis_global_net_delta, net_stock, net_delta_pct         (de 02)
#     vix, mp_shock, reserves_usd, real_interest_rate        (de Toledo)
#     fund_tna_usd, fund_return, fund_turnover, AI_share     (de Toledo)
#     fundamental_index, weak_fundamentals, spread            (de Toledo)
#
# Autores: Toledo, Montes Rojas, DiMotta
# =============================================================================

library(here)
library(tidyverse)
library(glue)

DATA_PROC   <- here("data", "processed")
DATA_INTERIM <- here("data", "interim")

# Países del modelo final (30: 19 EME + 11 AE; KEN y SGP excluidos)
EME_MODEL <- c("ARG","BRA","CHL","CHN","COL","CZE","HUN","IDN","IND",
               "MEX","MYS","NGA","PER","POL","RUS","THA","TUR","VNM","ZAF")
AE_MODEL  <- c("AUS","CAN","CHE","DEU","FRA","GBR","JPN","KOR","NLD","SWE","USA")
ALL_MODEL <- c(EME_MODEL, AE_MODEL)


# =============================================================================
# 1. CARGAR INPUTS
# =============================================================================

message("=================================================================")
message(" 02b_merge_panel_extended.R                                      ")
message("=================================================================\n")

# 1a. Panel base de 02 (Toledo + BIS, 20 EMEs)
panel_base <- read_csv(
  file.path(DATA_PROC, "panel_master.csv"),
  show_col_types = FALSE
)
message(glue("panel_master (02):     {nrow(panel_base)} filas × {ncol(panel_base)} cols"))
message(glue("  Países: {n_distinct(panel_base$iso3c)} | ",
             "Período: {min(panel_base$year)}Q{min(panel_base$quarter[panel_base$year==min(panel_base$year)])} → ",
             "{max(panel_base$year)}Q{max(panel_base$quarter[panel_base$year==max(panel_base$year)])}"))

# 1b. Y_it trimestral real (01b)
equity_q <- read_csv(
  file.path(DATA_PROC, "imf_equity_quarterly.csv"),
  show_col_types = FALSE
) |>
  filter(iso3c %in% ALL_MODEL) |>
  select(iso3c, year, quarter,
         portfolio_equity_usd_q,
         equity_indicator = indicator_used,
         equity_entry     = entry_used)

message(glue("\nimf_equity_quarterly:  {nrow(equity_q)} filas | ",
             "{n_distinct(equity_q$iso3c)} países"))

# 1c. Controles macro WEO (01c)
macro_q <- read_csv(
  file.path(DATA_PROC, "imf_macro_controls_quarterly.csv"),
  show_col_types = FALSE
) |>
  filter(iso3c %in% ALL_MODEL) |>
  select(iso3c, year, quarter, date,
         gdp_growth, ca_gdp, debt_gdp)

message(glue("imf_macro_controls:    {nrow(macro_q)} filas | ",
             "{n_distinct(macro_q$iso3c)} países"))


# =============================================================================
# 2. BLOQUE EME: actualizar panel Toledo con Y_it y controles IMF
# =============================================================================

message("\n── Bloque EME: actualizando panel Toledo ──")

# Variables a ELIMINAR del panel Toledo (serán reemplazadas por versiones IMF)
# Variables Toledo reemplazadas por versiones IMF/WEO
# debt_gdp también se elimina aquí para evitar .x/.y duplicados en el join con macro_q
vars_reemplazar <- c("portfolio_equity_usd", "gdp_growth", "ca_gdp", "debt_gdp",
                     "gdp_growth_z", "ca_gdp_z", "debt_gdp_z")

panel_eme <- panel_base |>
  
  # Excluir KEN (sin Y_it IMF BOP)
  filter(iso3c %in% EME_MODEL) |>
  
  # Eliminar columnas que serán reemplazadas
  select(-any_of(vars_reemplazar)) |>
  
  # Unir Y_it trimestral (IMF BOP)
  left_join(equity_q, by = c("iso3c", "year", "quarter")) |>
  
  # Unir controles WEO
  left_join(
    macro_q |> select(iso3c, year, quarter, gdp_growth, ca_gdp, debt_gdp),
    by = c("iso3c", "year", "quarter")
  ) |>
  
  mutate(country_group = "EME")

message(glue("  EMEs tras update: {nrow(panel_eme)} filas | ",
             "{n_distinct(panel_eme$iso3c)} países"))

# Verificar que no se multiplicaron filas
stopifnot(
  "Merge EME multiplicó filas" =
    nrow(panel_eme) == nrow(panel_base |> filter(iso3c %in% EME_MODEL))
)
message("  ✓ Sin multiplicación de filas (EME)")


# =============================================================================
# 3. BLOQUE AE: construir filas para las economías avanzadas
# =============================================================================

message("\n── Bloque AE: construyendo filas para AEs ──")

# Los AEs tienen Y_it y controles macro, pero las variables BIS (proxies,
# bis_stock, etc.) y las variables de Toledo (vix, mp_shock, fund_*,
# fundamental_index, etc.) se agregarán en scripts posteriores:
#   - BIS proxies (A_speed, A_herding): en 03_build_proxies.R
#   - vix, mp_shock, r_t_hf: son globales → se unen por (year, quarter) en 04
#   - fund_*, AI_share: no disponibles para AEs → NA
#   - fundamental_index, weak_fundamentals: no aplican → NA

# Columnas del panel_eme que NO tienen los AEs (quedarán NA automáticamente)
# Se documentan para el data appendix

ae_only_cols_na <- c(
  # BIS (se llenan en 03_build_proxies para los que tienen cobertura)
  "bis_stock", "bis_delta_pct", "bis_vol_rolling", "bis_vol_adj",
  "bis_global_delta", "is_observed", "net_stock", "net_delta_pct",
  "bis_global_net_delta",
  # Toledo-specific
  "mp_shock",           # se une por (year, quarter) en 04_usmpd_merge
  "vix",                # se une por (year, quarter) en 04_usmpd_merge
  "reserves_usd", "real_interest_rate", "spread",
  "fund_tna_usd", "fund_return", "fund_turnover",
  "AI_share", "fundamental_index", "weak_fundamentals",
  "debt_gdp_z", "reserves_usd_z",
  "gmd_unemp", "gmd_govdebt", "gmd_inv", "gmd_cons",
  "gmd_imports", "gmd_exports", "gmd_pop", "gmd_rGDP", "gmd_govdef",
  "gmd_unemp_z", "gmd_govdebt_z", "gmd_inv_z"
)

# Construir tibble AE con las columnas disponibles
# BIS data para AEs: bis_delta_pct y global_delta necesarios para A_speed/A_herding en 03
bis_ae <- read_csv(file.path(DATA_INTERIM, "lbs_panel_clean.csv"),
                   show_col_types = FALSE) |>
  filter(iso3c %in% AE_MODEL, position == "assets", sector == "total") |>
  select(iso3c, year, quarter,
         bis_stock        = OBS_VALUE,
         bis_delta_pct    = delta_pct,
         bis_vol_rolling  = vol_rolling,
         bis_vol_adj      = vol_rolling_adj,
         bis_global_delta = global_delta,
         is_observed)

bis_net_ae <- read_csv(file.path(DATA_INTERIM, "lbs_net_flows.csv"),
                       show_col_types = FALSE) |>
  filter(iso3c %in% AE_MODEL) |>
  select(iso3c, year, quarter, net_stock, net_delta_pct)

bis_global_net <- read_csv(file.path(DATA_INTERIM, "lbs_global_delta_net.csv"),
                           show_col_types = FALSE) |>
  select(year, quarter, bis_global_net_delta = global_net_delta)

message(glue("  BIS AE: {nrow(bis_ae)} filas | {n_distinct(bis_ae$iso3c)} países"))

panel_ae <- equity_q |>
  filter(iso3c %in% AE_MODEL) |>
  left_join(
    macro_q |> filter(iso3c %in% AE_MODEL),
    by = c("iso3c", "year", "quarter")
  ) |>
  left_join(bis_ae,        by = c("iso3c", "year", "quarter")) |>
  left_join(bis_net_ae,    by = c("iso3c", "year", "quarter")) |>
  left_join(bis_global_net, by = c("year", "quarter")) |>
  mutate(country_group = "AE") |>
  arrange(iso3c, year, quarter)

message(glue("  AEs: {nrow(panel_ae)} filas | {n_distinct(panel_ae$iso3c)} países"))

# Verificar cobertura Y_it AE
ae_equity_cov <- panel_ae |>
  group_by(iso3c) |>
  summarise(
    n_obs      = n(),
    pct_na_yit = round(mean(is.na(portfolio_equity_usd_q)) * 100, 1),
    .groups    = "drop"
  ) |>
  arrange(pct_na_yit)

message("\n  Cobertura Y_it por AE:")
print(ae_equity_cov, n = 15)


# =============================================================================
# 4. BIND: construir panel extendido (EME + AE)
# =============================================================================

message("\n── Construyendo panel extendido (bind_rows EME + AE) ──")

panel_extended <- bind_rows(panel_eme, panel_ae) |>
  mutate(date = lubridate::make_date(year, (quarter - 1L) * 3L + 1L, 1L)) |>
  arrange(iso3c, year, quarter)

# Propagar variables globales a AEs por (year, quarter)
# vix y fed_funds_rate son idénticas para todos los países en cada trimestre.
# En Toledo solo figuran para EMEs — las extraemos y las rellenamos para AEs.
global_quarterly <- panel_extended |>
  filter(country_group == "EME") |>
  select(year, quarter, vix, fed_funds_rate, fed_funds_change) |>
  distinct(year, quarter, .keep_all = TRUE)

panel_extended <- panel_extended |>
  left_join(
    global_quarterly |> rename(vix_g = vix,
                               fed_g = fed_funds_rate,
                               fed_ch_g = fed_funds_change),
    by = c("year", "quarter")
  ) |>
  mutate(
    vix              = coalesce(vix,              vix_g),
    fed_funds_rate   = coalesce(fed_funds_rate,   fed_g),
    fed_funds_change = coalesce(fed_funds_change, fed_ch_g)
  ) |>
  select(-vix_g, -fed_g, -fed_ch_g)

message(glue("  vix NA tras propagación: {sum(is.na(panel_extended$vix))} ",
             "(esperado: 0)"))

message(glue("\n  Panel extendido: {nrow(panel_extended)} filas × {ncol(panel_extended)} cols"))
message(glue("  Países: {n_distinct(panel_extended$iso3c)} ",
             "({sum(ALL_MODEL %in% unique(panel_extended$iso3c))} de {length(ALL_MODEL)} esperados)"))

# =============================================================================
# 4b. JOIN SHOCKS JK (resuelve STOP del Analysis Contract)
#     CONVENCIÓN VERIFICADA: negativo = expansivo (2008-12-16 MP_pm = -0.25,
#     recorte de emergencia). MISMA convención que r_t corregido (= -r_t_hf).
#     => NO re-negar estas series en 07_estimation_jk.R.
#     Nombres de columna IDÉNTICOS a los de 03c para no romper 07.
# =============================================================================

message("\n── Bloque JK: integrando shocks Jarociński-Karadi ──")

jk_quarterly <- read_csv(here("data", "raw", "shocks_fed_jk_t.csv"),
                         show_col_types = FALSE) |>
  mutate(
    date    = as.Date(start),
    year    = lubridate::year(date),
    quarter = lubridate::quarter(date)
  ) |>
  group_by(year, quarter) |>
  summarise(
    jk_MP_pm   = sum(MP_pm,      na.rm = TRUE),
    jk_CBI_pm  = sum(CBI_pm,     na.rm = TRUE),
    jk_MP_med  = sum(MP_median,  na.rm = TRUE),
    jk_CBI_med = sum(CBI_median, na.rm = TRUE),
    jk_pc1     = sum(pc1,        na.rm = TRUE),
    n_fomc     = n(),
    .groups    = "drop"
  )

panel_extended <- panel_extended |>
  left_join(jk_quarterly, by = c("year", "quarter"))

message(glue("  JK: obs con jk_MP_pm no-NA: {sum(!is.na(panel_extended$jk_MP_pm))}"))
message(glue("  JK: rango cubierto {min(panel_extended$year[!is.na(panel_extended$jk_MP_pm)])}",
             "–{max(panel_extended$year[!is.na(panel_extended$jk_MP_pm)])}"))

# =============================================================================
# 5. DIAGNÓSTICOS
# =============================================================================

message("\n=== Diagnóstico de cobertura ===\n")

# 5a. Cobertura de Y_it por grupo
message("── Y_it (portfolio_equity_usd_q) ──")
panel_extended |>
  group_by(country_group, iso3c) |>
  summarise(
    n_obs      = n(),
    pct_na_yit = round(mean(is.na(portfolio_equity_usd_q)) * 100, 1),
    t_start    = min(.data$date, na.rm = TRUE),
    t_end      = max(.data$date, na.rm = TRUE),
    .groups    = "drop"
  ) |>
  arrange(country_group, pct_na_yit) |>
  print(n = 40)

# 5b. Variables clave: NAs por columna
message("\n── NAs en variables del modelo base ──")
model_vars <- c("portfolio_equity_usd_q", "gdp_growth", "ca_gdp",
                "vix", "bis_vol_adj", "bis_delta_pct")
panel_extended |>
  summarise(across(
    any_of(model_vars),
    ~ paste0(sum(is.na(.x)), " NA (", round(mean(is.na(.x))*100,1), "%)")
  )) |>
  pivot_longer(everything(), names_to = "variable", values_to = "NAs") |>
  print()

# 5c. Anti-explosión: verificar que el panel es un panel balanceado
#     dentro de cada grupo (cada país tiene exactamente las mismas fechas)
n_dates_by_ctry <- panel_extended |>
  count(iso3c) |>
  pull(n) |>
  unique()

if (length(n_dates_by_ctry) <= 3) {
  message(glue("\n  ✓ Obs por país: {paste(sort(n_dates_by_ctry), collapse=', ')} ",
               "(variación esperada por CHN/MYS/NGA/VNM)"))
} else {
  message(glue("\n  ⚠ Obs por país muy dispares: {paste(sort(n_dates_by_ctry), collapse=', ')}"))
}

# 5d. Verificar que las variables globales (vix, mp_shock) están en el panel EME
global_vars <- c("vix", "mp_shock")
for (v in global_vars) {
  if (v %in% names(panel_extended)) {
    n_eme <- sum(!is.na(panel_extended[[v]][panel_extended$country_group == "EME"]))
    n_ae  <- sum(!is.na(panel_extended[[v]][panel_extended$country_group == "AE"]))
    message(glue("  {v}: EME={n_eme} no-NA, AE={n_ae} no-NA ",
                 "(AE=0 esperado — se unirá en 04_usmpd_merge)"))
  }
}


# =============================================================================
# 6. EXPORT
# =============================================================================

output_path <- file.path(DATA_PROC, "panel_master_extended.csv")
write_csv(panel_extended, output_path)

message(glue("\n✓ Guardado: {output_path}"))
message(glue("  {nrow(panel_extended)} filas × {ncol(panel_extended)} columnas"))

message("\n=================================================================")
message(" PRÓXIMO PASO: 03_build_proxies.R                                ")
message("  Cambiar input de panel_master.csv → panel_master_extended.csv  ")
message("  BIS proxies (A_speed, A_herding) se agregarán para los 30 países")
message("  que tienen cobertura LBS (AEs ya incluidos en 01_bis_download)  ")
message("  vix y mp_shock (globales) se unen por (year, quarter) → aplica ")
message("  automáticamente a AEs en 04_usmpd_merge                        ")
message("=================================================================\n")