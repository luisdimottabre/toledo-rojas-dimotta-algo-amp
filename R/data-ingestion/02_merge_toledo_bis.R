# =============================================================================
# 02_merge_toledo_bis.R
# Merge del panel de Toledo con las proxies BIS
#
# Input:  data/interim/bis_panel_clean.csv
#         panel_trimestral.csv (Toledo)
# Output: data/processed/panel_master.csv
# =============================================================================

library(tidyverse)

HERE         <- rstudioapi::getActiveProject()
DATA_INTERIM <- file.path(HERE, "data", "interim")
DATA_PROC    <- file.path(HERE, "data", "processed")

# ── 1. Cargar ─────────────────────────────────────────────────────────────────

toledo <- read_csv(
  "/home/chichot14/Documentos/Working paper Toledo-Rojas/panel_trimestral.csv",
  show_col_types = FALSE
)

bis <- read_csv(file.path(DATA_INTERIM, "bis_panel_clean.csv"),
                show_col_types = FALSE)

message("Toledo: ", nrow(toledo), " filas × ", ncol(toledo), " columnas")
message("BIS:    ", nrow(bis),    " filas × ", ncol(bis),    " columnas")

# ── 2. Seleccionar columnas BIS para el merge ─────────────────────────────────

bis_to_merge <- bis %>%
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
  left_join(bis_to_merge, by = c("iso3c", "year", "quarter"))

# ── 4. Diagnóstico ────────────────────────────────────────────────────────────

message("\nDimensiones panel_master: ", nrow(panel_master), " × ", ncol(panel_master))
message("Obs con bis_vol_adj:   ", sum(!is.na(panel_master$bis_vol_adj)))
message("Obs con bis_delta_pct: ", sum(!is.na(panel_master$bis_delta_pct)))

cobertura <- panel_master %>%
  group_by(iso3c) %>%
  summarise(
    n_total  = n(),
    n_bis    = sum(!is.na(bis_stock)),
    n_vol    = sum(!is.na(bis_vol_adj)),
    pct_bis  = round(n_bis / n_total * 100, 1),
    .groups  = "drop"
  ) %>%
  arrange(desc(pct_bis))

message("\n=== Cobertura BIS en panel master ===")
print(cobertura, n = 20)

# ── 5. Guardar ────────────────────────────────────────────────────────────────

write_csv(panel_master, file.path(DATA_PROC, "panel_master.csv"))
write_csv(cobertura,    file.path(DATA_INTERIM, "merge_coverage_report.csv"))

message("\nGuardado: data/processed/panel_master.csv")
message("02_merge_toledo_bis.R completado.")