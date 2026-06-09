# =============================================================================
# 04b_clustering_exploration.R
# PCA + k-means sobre proxies BIS: EME-only, AE-only, combinado (30 paises)
#
# Metodología:
#   1. PCA sobre features estandarizadas → seleccionar PCs con >= 80% varianza
#   2. k óptimo por silhouette máximo (+ WSS y gap stat como diagnóstico)
#   3. k-means sobre scores PCA → elimina redundancia por multicolinealidad
#   4. Biplot PCA con clusters superpuestos + scatter en espacio original
#
# Features: herding_mean, herding_net_mean, speed_p90, flow_vol
# sync_global excluido: cor(sync_global, herding_mean) = 0.78 → redundante
#
# Input:  data/processed/panel_master_proxies.csv
# Output: data/interim/cluster_assignments.csv          (EME, canónico)
#         data/interim/cluster_assignments_ae.csv       (AE, comparativo)
#         data/interim/cluster_assignments_combined.csv (30 paises, referencia)
#         reports/figures/04b_fig_*
# =============================================================================

library(tidyverse)
library(factoextra)
library(cluster)
library(patchwork)
library(ggrepel)
library(RColorBrewer)
library(here)

FIGURES_DIR  <- here("reports", "figures")
DATA_INTERIM <- here("data", "interim")

FEATURE_VARS <- c("herding_mean", "herding_net_mean", "speed_p90", "flow_vol")


# ── 1. Cargar panel y construir features a nivel pais ─────────────────────────

panel <- read_csv(here("data", "processed", "panel_master_proxies.csv"),
                  show_col_types = FALSE)

country_features <- panel |>
  group_by(iso3c, country_group) |>
  summarise(
    herding_mean     = mean(A_herding,     na.rm = TRUE),
    herding_net_mean = mean(A_herding_net, na.rm = TRUE),
    speed_p90        = quantile(A_speed,   0.90, na.rm = TRUE),
    flow_vol         = sd(bis_delta_pct,   na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(!is.na(herding_mean))

n_eme  <- sum(country_features$country_group == "EME")
n_ae   <- sum(country_features$country_group == "AE")
message("Paises — EME: ", n_eme, " | AE: ", n_ae, " | Total: ", nrow(country_features))

stopifnot(n_eme >= 10, n_ae >= 4)


# ── 2. Pipeline completo: PCA → selección k → k-means → visualizaciones ──────
#
# El clustering se hace sobre los scores PCA, no sobre las features originales.
# Esto elimina la multicolinealidad residual entre features y hace que las
# distancias euclídeas en el espacio de clustering sean más interpretables.

run_analysis <- function(df, group_label, file_tag, k_override = NULL) {

  n <- nrow(df)

  # -- PCA --
  mat      <- df |> select(all_of(FEATURE_VARS)) |> as.matrix() |> scale()
  rownames(mat) <- df$iso3c
  pca_res  <- prcomp(mat, center = FALSE, scale. = FALSE)
  var_exp  <- cumsum(pca_res$sdev^2 / sum(pca_res$sdev^2))
  n_pcs    <- max(2L, which(var_exp >= 0.80)[1L])
  pc_scores <- pca_res$x[, 1:n_pcs, drop = FALSE]

  message(sprintf("[%s] n=%d | PCs seleccionados: %d (%.1f%% varianza)",
    group_label, n, n_pcs, var_exp[n_pcs] * 100))

  # -- Scree plot --
  p_scree <- fviz_eig(pca_res, addlabels = TRUE, ncp = length(pca_res$sdev)) +
    geom_vline(xintercept = n_pcs + 0.5, linetype = "dashed", color = "red") +
    labs(
      title    = paste0("Varianza explicada — ", group_label),
      subtitle = sprintf("%d PCs → %.1f%% varianza | línea roja = corte 80%%",
                         n_pcs, var_exp[n_pcs] * 100)
    ) +
    theme_minimal(base_size = 10)

  # -- Selección de k: silhouette sobre scores PCA --
  k_max   <- min(6L, n - 1L)
  k_range <- 2L:k_max

  sil_vals <- sapply(k_range, function(k) {
    set.seed(42)
    km  <- kmeans(pc_scores, centers = k, nstart = 50)
    sil <- silhouette(km$cluster, dist(pc_scores))
    mean(sil[, 3])
  })

  k_sil <- k_range[which.max(sil_vals)]
  k_opt <- if (!is.null(k_override)) k_override else k_sil
  message(sprintf("[%s] Silhouette por k: %s → k_sil = %d%s",
    group_label,
    paste(sprintf("k%d=%.3f", k_range, sil_vals), collapse = " | "),
    k_sil,
    if (!is.null(k_override)) sprintf(" | k_override = %d (forzado)", k_override) else ""))

  # -- Diagnóstico WSS --
  p_wss <- fviz_nbclust(pc_scores, kmeans, method = "wss",
                         k.max = k_max, linecolor = "#2166ac") +
    geom_vline(xintercept = k_opt, linetype = "dashed", color = "red") +
    labs(
      title    = paste0("Codo (WSS) — ", group_label),
      subtitle = paste0("k_opt = ", k_opt, " (línea roja)")
    ) +
    theme_minimal(base_size = 10)

  # -- Diagnóstico silhouette --
  p_sil <- fviz_nbclust(pc_scores, kmeans, method = "silhouette",
                         k.max = k_max, linecolor = "#d6604d") +
    geom_vline(xintercept = k_opt, linetype = "dashed", color = "red") +
    labs(
      title    = paste0("Silhouette máximo — ", group_label),
      subtitle = sprintf("k_opt = %d (avg sil = %.3f)", k_opt, max(sil_vals))
    ) +
    theme_minimal(base_size = 10)

  # -- Diagnóstico gap statistic --
  p_gap <- fviz_nbclust(pc_scores, kmeans, method = "gap_stat",
                         k.max = k_max, nboot = 100, linecolor = "#4dac26") +
    geom_vline(xintercept = k_opt, linetype = "dashed", color = "red") +
    labs(
      title    = paste0("Gap statistic — ", group_label),
      subtitle = "Referencia nula: distribución uniforme bootstrap (B=100)"
    ) +
    theme_minimal(base_size = 10)

  # -- k-means final sobre scores PCA --
  set.seed(42)
  km_final  <- kmeans(pc_scores, centers = k_opt, nstart = 50, iter.max = 100)
  cluster_f <- as.factor(km_final$cluster)

  df_out <- df |>
    mutate(cluster   = as.integer(km_final$cluster),
           cluster_f = cluster_f)

  # -- PCA biplot con clusters superpuestos --
  # fviz_pca_biplot: puntos = países en espacio PC; flechas = loadings de features
  p_biplot <- fviz_pca_biplot(
    pca_res,
    habillage   = cluster_f,
    addEllipses = TRUE, ellipse.type = "convex",
    geom.ind    = "text", geom.var = "arrow",
    repel       = TRUE, labelsize = 3.2,
    col.var     = "black", alpha.var = 0.8, arrowsize = 0.5
  ) +
    labs(
      title    = paste0("PCA biplot — ", group_label),
      subtitle = sprintf("k=%d clusters | PC1+PC2 = %.1f%% varianza | Flechas = loadings",
                         k_opt, var_exp[2] * 100),
      caption  = "Elipses = envolventes convexas por cluster"
    ) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom")

  # -- Scatter en espacio original (herding vs speed) --
  n_colors  <- max(3L, k_opt)
  palette_k <- brewer.pal(n_colors, "Set1")[1:k_opt]
  names(palette_k) <- as.character(1:k_opt)

  p_scatter <- df_out |>
    ggplot(aes(x = herding_mean, y = speed_p90,
               color = cluster_f, label = iso3c)) +
    geom_point(size = 3.5, alpha = 0.85) +
    geom_text_repel(size = 3.1, fontface = "bold", max.overlaps = 20) +
    scale_color_manual(values = palette_k,
                       labels = paste("Cluster", 1:k_opt)) +
    geom_vline(xintercept = mean(df_out$herding_mean),
               linetype = "dashed", color = "gray60") +
    geom_hline(yintercept = mean(df_out$speed_p90),
               linetype = "dashed", color = "gray60") +
    labs(
      title    = paste0("Herding vs Velocidad — ", group_label),
      subtitle = "Cuadrante sup. derecho = mayor comportamiento algorítmico",
      x        = "A_herding promedio",
      y        = "A_speed P90",
      color    = NULL,
      caption  = sprintf("k=%d (silhouette max). PCA sobre: %s.",
                         k_opt, paste(FEATURE_VARS, collapse = ", "))
    ) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom")

  list(
    features  = df_out,
    pca       = pca_res,
    km        = km_final,
    k         = k_opt,
    n_pcs     = n_pcs,
    var_exp   = var_exp,
    sil_vals  = sil_vals,
    k_range   = k_range,
    p_scree   = p_scree,
    p_wss     = p_wss,
    p_sil     = p_sil,
    p_gap     = p_gap,
    p_biplot  = p_biplot,
    p_scatter = p_scatter,
    label     = group_label,
    tag       = file_tag
  )
}


# ── 3. Correr análisis por grupo ──────────────────────────────────────────────

res_eme  <- run_analysis(
  filter(country_features, country_group == "EME"), "EME (N=19)", "eme")
res_ae   <- run_analysis(
  filter(country_features, country_group == "AE"),  "AE (N=11)",  "ae",
  k_override = 3L)  # silhouette elige k=5 (KOR singleton); k=3 más robusto con N=11
res_comb <- run_analysis(
  country_features, "Combinado (N=30)", "combined")


# ── 4. Guardar figuras ────────────────────────────────────────────────────────

save_group_figures <- function(res) {
  tag   <- res$tag
  label <- res$label

  # 4a. Diagnósticos de selección k (scree + WSS + silhouette + gap)
  ggsave(
    file.path(FIGURES_DIR, paste0("04b_fig_diagnosticos_", tag, ".png")),
    (res$p_scree | res$p_wss) / (res$p_sil | res$p_gap),
    width = 12, height = 9, dpi = 150
  )
  message("Guardado: 04b_fig_diagnosticos_", tag, ".png")

  # 4b. PCA biplot con clusters
  ggsave(
    file.path(FIGURES_DIR, paste0("04b_fig_pca_biplot_", tag, ".png")),
    res$p_biplot,
    width = 9, height = 7, dpi = 150
  )
  message("Guardado: 04b_fig_pca_biplot_", tag, ".png")

  # 4c. Scatter en espacio original
  ggsave(
    file.path(FIGURES_DIR, paste0("04b_fig_scatter_", tag, ".png")),
    res$p_scatter,
    width = 8, height = 6, dpi = 150
  )
  message("Guardado: 04b_fig_scatter_", tag, ".png")
}

save_group_figures(res_eme)
save_group_figures(res_ae)
save_group_figures(res_comb)


# ── 5. Scatter combinado: todos los 30 en espacio de features originales ──────
# Forma = grupo (EME/AE), color = cluster combinado (calibrado sobre los 30)

palette_comb <- brewer.pal(max(3L, res_comb$k), "Set1")[1:res_comb$k]
names(palette_comb) <- as.character(1:res_comb$k)

p_comb_all <- res_comb$features |>
  ggplot(aes(x = herding_mean, y = speed_p90,
             color = cluster_f, shape = country_group, label = iso3c)) +
  geom_point(size = 3.5, alpha = 0.85) +
  geom_text_repel(size = 2.9, max.overlaps = 30) +
  scale_color_manual(values = palette_comb,
                     labels = paste("Cluster", 1:res_comb$k)) +
  scale_shape_manual(values = c("EME" = 16, "AE" = 17),
                     labels = c("EME (N=19)", "AE (N=11)")) +
  geom_vline(xintercept = mean(res_comb$features$herding_mean),
             linetype = "dashed", color = "gray60") +
  geom_hline(yintercept = mean(res_comb$features$speed_p90),
             linetype = "dashed", color = "gray60") +
  labs(
    title    = paste0("30 paises en espacio de proxies (k=", res_comb$k, " combinado)"),
    subtitle = "Círculos = EME, triángulos = AE. Clusters calibrados sobre muestra conjunta.",
    x        = "A_herding promedio",
    y        = "A_speed P90",
    color    = "Cluster", shape = "Grupo",
    caption  = paste0("PCA sobre: ", paste(FEATURE_VARS, collapse = ", "),
                      ". BIS LBS 2000-2024.")
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(file.path(FIGURES_DIR, "04b_fig_scatter_combined_grupos.png"),
       p_comb_all, width = 10, height = 7, dpi = 150)
message("Guardado: 04b_fig_scatter_combined_grupos.png")


# ── 6. Evolución temporal del herding (clusters EME — canónico) ───────────────

panel_con_cluster <- panel |>
  filter(country_group == "EME") |>
  left_join(res_eme$features |> select(iso3c, cluster_f), by = "iso3c") |>
  filter(!is.na(cluster_f))

palette_eme <- brewer.pal(max(3L, res_eme$k), "Set1")[1:res_eme$k]
names(palette_eme) <- as.character(1:res_eme$k)

p_temporal <- panel_con_cluster |>
  filter(!is.na(A_herding)) |>
  mutate(fecha = as.Date(paste(year, quarter * 3 - 2, "01", sep = "-"))) |>
  group_by(cluster_f, fecha) |>
  summarise(herding_cluster = mean(A_herding, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(x = fecha, y = herding_cluster, color = cluster_f)) +
  geom_line(linewidth = 0.9) +
  geom_smooth(method = "loess", span = 0.3, se = FALSE,
              linetype = "dashed", linewidth = 0.6) +
  scale_color_manual(values = palette_eme,
                     labels = paste("Cluster EME", 1:res_eme$k)) +
  labs(
    title    = sprintf("Herding por cluster EME (k=%d) — 2000-2024", res_eme$k),
    subtitle = "Clusters calibrados únicamente sobre EMEs (PCA + k-means)",
    x        = NULL,
    y        = "A_herding promedio",
    color    = NULL,
    caption  = "Línea sólida = promedio trimestral; punteada = tendencia LOESS"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(file.path(FIGURES_DIR, "04b_fig_herding_temporal_eme.png"),
       p_temporal, width = 10, height = 5, dpi = 150)
message("Guardado: 04b_fig_herding_temporal_eme.png")


# ── 7. Perfiles de cluster (consola) ─────────────────────────────────────────

print_profile <- function(res) {
  cat(sprintf("\n=== CLUSTERS %s (k=%d, %d PCs → %.1f%% var) ===\n",
    res$label, res$k, res$n_pcs, res$var_exp[res$n_pcs] * 100))
  res$features |>
    group_by(cluster_f) |>
    summarise(
      n          = n(),
      paises     = paste(sort(iso3c), collapse = ", "),
      herding    = round(mean(herding_mean),     3),
      herd_net   = round(mean(herding_net_mean), 3),
      speed_p90  = round(mean(speed_p90),        3),
      flow_vol   = round(mean(flow_vol),         3),
      .groups = "drop"
    ) |>
    print()
}

print_profile(res_eme)
print_profile(res_ae)
print_profile(res_comb)


# ── 8. Guardar asignaciones ───────────────────────────────────────────────────
# cluster_assignments.csv (canónico EME) es el que consumen 07b y 04c.

save_assignments <- function(res, path) {
  write_csv(
    res$features |>
      select(iso3c, cluster_k4 = cluster,
             herding_mean, herding_net_mean, speed_p90, flow_vol),
    path
  )
  message("Guardado: ", basename(path))
}

save_assignments(res_eme,  here(DATA_INTERIM, "cluster_assignments.csv"))
save_assignments(res_ae,   here(DATA_INTERIM, "cluster_assignments_ae.csv"))
save_assignments(res_comb, here(DATA_INTERIM, "cluster_assignments_combined.csv"))

message("\n04b_clustering_exploration.R completado.")
