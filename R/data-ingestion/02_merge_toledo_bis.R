# =============================================================================
# 02_merge_toledo_bis.R
# Merge del panel de Toledo con las proxies BIS
#
# Input:  data/interim/bis_panel_clean.csv
#         panel_trimestral.csv (Toledo)
# Output: data/processed/panel_master.csv
# =============================================================================

library(tidyverse)
library(here)

DATA_INTERIM <- here("data", "interim")
DATA_PROC    <- here("data", "processed")

# ── 1. Cargar ─────────────────────────────────────────────────────────────────

toledo <- read_csv(here("data", "raw", "panel_trimestral.csv"), show_col_types = FALSE)

bis <- read_csv(here("data", "interim", "lbs_panel_clean.csv"), show_col_types = FALSE)
net_flows <- read_csv(here("data", "interim", "lbs_net_flows.csv"), show_col_types = FALSE)
global_net <- read_csv(here("data", "interim", "lbs_global_delta_net.csv"),
                       show_col_types = FALSE) %>%
  select(year, quarter, bis_global_net_delta = global_net_delta)

message("Toledo: ", nrow(toledo), " filas × ", ncol(toledo), " columnas")
message("BIS:    ", nrow(bis),    " filas × ", ncol(bis),    " columnas")

# ── 2. Seleccionar columnas BIS para el merge ─────────────────────────────────

bis_to_merge <- bis %>%
  filter(position == "assets", sector == "total") %>%   # <-- esto primero
  select(
    iso3c, year, quarter,
    bis_stock        = OBS_VALUE,
    bis_delta_pct    = delta_pct,
    bis_vol_rolling  = vol_rolling,
    bis_vol_adj      = vol_rolling_adj,
    bis_global_delta = global_delta,
    is_observed
  )
# ── 3. Merge ──────────────────────────────────────────────────────────────────

panel_master <- toledo %>%
  left_join(bis_to_merge, by = c("iso3c", "year", "quarter")) %>%
  left_join(
    net_flows %>% select(iso3c, year, quarter, net_stock, net_delta_pct),
    by = c("iso3c", "year", "quarter")
  ) %>%
  left_join(global_net, by = c("year", "quarter"))  # <-- nuevo

# ── 4. Diagnóstico ────────────────────────────────────────────────────────────

message("\nDimensiones panel_master: ", nrow(panel_master), " × ", ncol(panel_master))
message("Obs con bis_vol_adj:   ", sum(!is.na(panel_master$bis_vol_adj)))
message("Obs con bis_delta_pct: ", sum(!is.na(panel_master$bis_delta_pct)))

# 4a. Verificar que el merge no multiplicó filas (chequeo anti-explosión)
stopifnot(
  "Merge multiplicó filas — revisá el filtro position×sector en bis_to_merge" =
    nrow(panel_master) == nrow(toledo)
)

# 4b. Países de Toledo sin match en BIS
sin_match_bis <- panel_master %>%
  group_by(iso3c) %>%
  summarise(n_bis = sum(!is.na(bis_stock)), .groups = "drop") %>%
  filter(n_bis == 0) %>%
  pull(iso3c)

if (length(sin_match_bis) > 0) {
  message("⚠ Países en Toledo sin datos BIS: ", paste(sin_match_bis, collapse = ", "))
} else {
  message("✓ Todos los países de Toledo tienen datos BIS")
}

# 4c. Cobertura por país + grupo
cobertura <- panel_master %>%
  left_join(
    bis %>% distinct(iso3c, group),    # trae el grupo desde el BIS ya cargado
    by = "iso3c"
  ) %>%
  group_by(iso3c, group) %>%
  summarise(
    n_total  = n(),
    n_bis    = sum(!is.na(bis_stock)),
    n_vol    = sum(!is.na(bis_vol_adj)),
    pct_bis  = round(n_bis / n_total * 100, 1),
    .groups  = "drop"
  ) %>%
  arrange(group, desc(pct_bis))

message("\n=== Cobertura BIS por país ===")
print(cobertura, n = 40)

# 4d. Resumen por grupo
message("\n=== Resumen por grupo ===")
cobertura %>%
  group_by(group) %>%
  summarise(
    n_paises        = n(),
    cobertura_media = round(mean(pct_bis), 1),
    cobertura_min   = min(pct_bis),
    paises_bajo_80  = sum(pct_bis < 80),
    .groups = "drop"
  ) %>%
  print()

message("\nDimensiones panel_master: ", nrow(panel_master), " × ", ncol(panel_master))

# ── 5. Guardar ────────────────────────────────────────────────────────────────

write_csv(panel_master, file.path(DATA_PROC, "panel_master.csv"))
write_csv(cobertura,    file.path(DATA_INTERIM, "merge_coverage_report.csv"))

message("\nGuardado: data/processed/panel_master.csv")
message("02_merge_toledo_bis.R completado.")