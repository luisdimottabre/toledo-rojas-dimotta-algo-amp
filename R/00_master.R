# =============================================================================
# 00_master.R
# Pipeline completo — Toledo-Rojas-DiMotta (2025)
# Ejecutar desde la raíz del proyecto (donde está el .Rproj o .here)
#
# Test rápido (~30 s, 1 país):
#   Rscript -e "TEST_MODE <- TRUE; source('R/00_master.R')"
#
# Pipeline completo:
#   Rscript R/00_master.R
#
# DAG de dependencias de datos:
#   01/01b/01c → 02 → 02b → 03_build_proxies → 04_usmpd_merge
#                                              ↓                 ↓
#                                    03b_prep_external    04b/04c clustering
#                                              ↓
#                           06_ext  05/07b/08/09/11  (estimación core)
#                                              ↓
#                                    10/A/B/C (apéndice)
# =============================================================================

library(here)

run_script <- function(path) {
  message("\n", strrep("=", 60))
  message("Corriendo: ", path)
  message(strrep("=", 60))
  source(here(path), echo = FALSE)
  message("✓ Completado: ", path)
}


# ── 1. DATA INGESTION ─────────────────────────────────────────────────────────
# BIS LBS via API + IMF BOP/WEO + panel Toledo
run_script("R/data-ingestion/01_bis_download.R")
run_script("R/data-ingestion/01b_imf_equity.R")
run_script("R/data-ingestion/01c_imf_macro_controls.R")
run_script("R/data-ingestion/02_merge_toledo_bis.R")
run_script("R/data-ingestion/02b_merge_panel_extended.R")   # agrega JK shocks


# ── 2. PROXY ENGINEERING ──────────────────────────────────────────────────────
# Construye A_speed, A_herding y versiones netas
run_script("R/proxy-engineering/03_build_proxies.R")        # → panel_master_proxies.csv

# Agrega sorpresas HF USMPD (r_t_hf) al panel canónico
# Debe correr ANTES de 03b para que panel_master_proxies_ext.csv tenga r_t_hf
run_script("R/data-ingestion/04_usmpd_merge.R")             # → panel_master_proxies.csv (actualiza)

# Panel extendido con variables dependientes alternativas (usa r_t_hf → debe ir después de 04)
run_script("R/data-ingestion/03b_prep_external.R")          # → panel_master_proxies_ext.csv

# Clustering descriptivo: PCA + k-means por grupo (EME, AE, combinado)
run_script("R/proxy-engineering/04b_clustering_exploration.R")  # → cluster_assignments*.csv
run_script("R/proxy-engineering/04c_cluster_characterization.R")


# ── 3. ESTIMACIÓN CORE ────────────────────────────────────────────────────────
# Muestra base: EME (N=19). Crisis = VIX>30. Clusters solo descriptivos.
run_script("R/estimation/05_panel_estimation.R")            # M1–M8, regímenes, MFX
run_script("R/estimation/07b_estimation_jk.R")              # robustez series JK
run_script("R/estimation/08_triple_interaccion.R")          # triple interacción crisis × proxy
run_script("R/estimation/07c_estimation_jk_herding.R")      # JK × A_herding (MT2 por componente MP/CBI)


# ── 4. ESTIMACIÓN EXTENDIDA ───────────────────────────────────────────────────
run_script("R/estimation/06_panel_estimation_ext.R")        # Y alternativos (bank, total)
run_script("R/estimation/09_local_projections.R")           # local projections (Jordà)
run_script("R/estimation/11_eme_vs_ae_comparison.R")        # falsificación pre-comprometida


# ── 5. APÉNDICE / ROBUSTEZ ────────────────────────────────────────────────────
# AR(1)=0.35 → Nickell bias ~1/T ~1% → negligible. Scripts de verificación.
run_script("R/estimation/10_dynamic_panel.R")               # panel dinámico (Arellano-Bond)
run_script("R/proxy-engineering/A_testing_frequencies.R")   # tests de frecuencia de proxies
run_script("R/proxy-engineering/B_gmm_table.R")             # FE vs GMM
run_script("R/proxy-engineering/C_kiviet_lsdvc.R")          # corrección Kiviet (LSDVC)
run_script("R/estimation/12_nbfi_estimation.R")             # flujos NBFI por sub-muestra (EME/AE/combinado)


message("\n", strrep("=", 60))
message("Pipeline completo. Outputs en reports/figures/")
message(strrep("=", 60))