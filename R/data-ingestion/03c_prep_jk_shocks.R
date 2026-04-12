# 03c_prep_jk_shocks.R
# Integra shocks Jarociński-Karadi (evento FOMC → trimestral) al panel principal
# Input:  data/raw/shocks_fed_jk_t.csv                          # ← era _m.csv
#         data/processed/panel_master_proxies.csv
# Output: data/processed/panel_master_proxies_jk.csv

library(tidyverse)
library(lubridate)                                              # ← faltaba para year() y quarter()
library(here)

# ── 1. Cargar y agregar a trimestral ──────────────────────────────────────────
# Los shocks son sorpresas en reuniones FOMC — una fila por reunión, se suman por trimestre
jk_quarterly <- read_csv(here("data/raw/shocks_fed_jk_t.csv"),
                         show_col_types = FALSE) |>
  mutate(
    date    = as.Date(str_extract(start, "^[0-9-]+")),
    year    = year(date),
    quarter = quarter(date)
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

# ── 2. Merge al panel ─────────────────────────────────────────────────────────
panel <- read_csv(here("data/processed/panel_master_proxies.csv"),
                  show_col_types = FALSE)

panel_jk <- panel |>
  left_join(jk_quarterly, by = c("year", "quarter"))

# Diagnóstico de cobertura
message("Obs con jk_MP_pm no-NA: ", sum(!is.na(panel_jk$jk_MP_pm)))
message("Rango temporal cubierto: ",
        min(panel_jk$year[!is.na(panel_jk$jk_MP_pm)]), "–",
        max(panel_jk$year[!is.na(panel_jk$jk_MP_pm)]))

message("Columnas net en panel_jk: ",
        paste(grep("net", names(panel_jk), value = TRUE), collapse = ", "))
  
write_csv(panel_jk, here("data/processed/panel_master_proxies_jk.csv"))
message("Guardado: panel_master_proxies_jk.csv")
message("Columnas nuevas: jk_MP_pm, jk_CBI_pm, jk_MP_med, jk_CBI_med, jk_pc1, n_fomc")