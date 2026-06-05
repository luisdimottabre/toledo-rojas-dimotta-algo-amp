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
run_script("R/data-ingestion/01b_imf_equity.R")
run_script("R/data-ingestion/01c_imf_macro_controls.R")
run_script("R/data-ingestion/02_merge_toledo_bis.R")
run_script("R/data-ingestion/02b_merge_panel_extended.R")

# ── PROXY ENGINEERING ──────────────────────────────────────────────────────────
run_script("R/proxy-engineering/03_build_proxies.R")
run_script("R/proxy-engineering/04b_clustering_exploration.R")
run_script("R/proxy-engineering/04c_cluster_characterization.R")

# ── USMPD (dependen de panel_master_proxies.csv de 03_build_proxies) ──────
run_script("R/data-ingestion/04_usmpd_merge.R")

# ── ESTIMATION ─────────────────────────────────────────────────────────────────
run_script("R/estimation/05_panel_estimation.R")
run_script("R/estimation/07b_estimation_jk.R")


message("\n", strrep("=", 60))
message("Pipeline completo. Revisar reports/figures/ para outputs.")
message(strrep("=", 60))