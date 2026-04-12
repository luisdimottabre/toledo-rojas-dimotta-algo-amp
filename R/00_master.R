# =============================================================================
# 00_master.R
# Pipeline completo — Toledo-Rojas-DiMotta (2025)
# Ejecutar desde la raíz del proyecto (donde está el .Rproj)
# =============================================================================

library(here)

run_script <- function(path) {
  message("\n", strrep("=", 60))
  message("Corriendo: ", path)
  message(strrep("=", 60))
  source(here(path), echo = FALSE)
  message("✓ Completado: ", path)
}

# ── DATA INGESTION ─────────────────────────────────────────────────────────────
run_script("R/data-ingestion/01_bis_download.R")
run_script("R/data-ingestion/02_merge_toledo_bis.R")
run_script("R/data-ingestion/03c_prep_jk_shocks.R")
run_script("R/data-ingestion/04_usmpd_merge.R")

# ── PROXY ENGINEERING ──────────────────────────────────────────────────────────
run_script("R/proxy-engineering/03_build_proxies.R")
run_script("R/proxy-engineering/04b_clustering_exploration.R")
run_script("R/proxy-engineering/04c_cluster_characterization.R")

# ── ESTIMATION ─────────────────────────────────────────────────────────────────
run_script("R/estimation/05_panel_estimation.R")
run_script("R/estimation/06_panel_estimation_ext.R")
run_script("R/estimation/07_estimation_jk.R")

message("\n", strrep("=", 60))
message("Pipeline completo. Revisar reports/figures/ para outputs.")
message(strrep("=", 60))