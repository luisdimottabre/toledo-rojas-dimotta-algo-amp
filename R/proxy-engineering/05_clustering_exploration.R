# =============================================================================
# 05_clustering_exploration.R
# Análisis de clustering sobre proxies BIS
# Objetivo: detectar patrones de herding y velocidad de ajuste por tipo de país
#
# Hipótesis exploratoria: países más desarrollados financieramente tienen
# mayor sincronía (herding) y mayor velocidad de ajuste (A_speed)
#
# Input:  data/processed/panel_master_proxies.csv
# Output: data/interim/cluster_assignments.csv
#         reports/figures/cluster_*.png
# =============================================================================

library(tidyverse)
library(factoextra)   # visualización de clusters
library(cluster)      # algoritmos de clustering
library(patchwork)

HERE        <- rstudioapi::getActiveProject()
DATA_PROC   <- file.path(HERE, "data", "processed")
DATA_INTERIM <- file.path(HERE, "data", "interim")
FIGURES_DIR <- file.path(HERE, "reports", "figures")

# ── 1. Cargar y construir features de clustering ──────────────────────────────
# Colapsamos el panel a nivel país — una fila por país
# Usamos estadísticas resumen que capturen el comportamiento estructural

panel <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                  show_col_types = FALSE)

# Features por país para el clustering
country_features <- panel %>%
  group_by(iso3c) %>%
  summarise(
    # Dimensión 1: Velocidad de ajuste (A_speed)
    speed_mean     = mean(A_speed,    na.rm = TRUE),
    speed_p90      = quantile(A_speed, 0.90, na.rm = TRUE), # colas gruesas
    speed_sd       = sd(A_speed,      na.rm = TRUE),
    
    # Dimensión 2: Herding (A_herding)
    herding_mean   = mean(A_herding,  na.rm = TRUE),
    herding_trend  = {                # ¿el herding aumentó con el tiempo?
      df_tmp <- data.frame(
        h = A_herding[!is.na(A_herding)],
        t = seq_along(A_herding[!is.na(A_herding)])
      )
      if (nrow(df_tmp) < 10) NA_real_
      else coef(lm(h ~ t, data = df_tmp))[2]
    },
    
    # Dimensión 3: Magnitud y volatilidad de flujos
    flow_mean      = mean(abs(bis_delta_pct), na.rm = TRUE),
    flow_vol       = sd(bis_delta_pct,        na.rm = TRUE),
    
    # Dimensión 4: Sincronía con ciclo global
    # Correlación entre flujos locales y global_delta (estática, para clustering)
    sync_global    = cor(bis_delta_pct, bis_global_delta,
                         use = "pairwise.complete.obs"),
    .groups = "drop"
  ) %>%
  filter(!is.na(herding_mean))  # descartar países sin A_herding

message("Países para clustering: ", nrow(country_features))

# ── 2. Preparar matriz para clustering ────────────────────────────────────────

# Seleccionar features más informativas (evitar redundancia)
features_matrix <- country_features %>%
  select(herding_mean, speed_p90, flow_vol, sync_global) %>%
  scale()   # estandarizar — crítico para k-means

rownames(features_matrix) <- country_features$iso3c

# ── 3. Determinar número óptimo de clusters ───────────────────────────────────

# Método del codo (WSS)
p_elbow <- fviz_nbclust(
  features_matrix,
  kmeans,
  method  = "wss",
  k.max   = 8,
  linecolor = "#2166ac"
) +
  labs(title = "Método del codo — número óptimo de clusters",
       subtitle = "Within-cluster sum of squares") +
  theme_minimal(base_size = 11)

# Silhouette
p_silhouette <- fviz_nbclust(
  features_matrix,
  kmeans,
  method  = "silhouette",
  k.max   = 8,
  linecolor = "#d6604d"
) +
  labs(title = "Silhouette — número óptimo de clusters") +
  theme_minimal(base_size = 11)

ggsave(file.path(FIGURES_DIR, "cluster_optimal_k.png"),
       p_elbow + p_silhouette,
       width = 12, height = 5, dpi = 150)

message("Gráfico guardado: cluster_optimal_k.png")

# ── 4. K-means con k=3 ────────────────────────────────────────────────────────
# k=3 tiene sentido teórico: avanzados / emergentes integrados / emergentes periféricos

set.seed(42)
km4 <- kmeans(features_matrix, centers = 4, nstart = 50, iter.max = 100)

country_features <- country_features %>%
  mutate(cluster_k4 = as.factor(km4$cluster))

message("\n=== Asignación de clusters (k=4) ===")
print(country_features %>% select(iso3c, cluster_k4) %>% arrange(cluster_k4))

# ── 5. Caracterización de clusters ───────────────────────────────────────────

cluster_profile <- country_features %>%
  group_by(cluster_k4) %>%
  summarise(
    n_paises      = n(),
    paises        = paste(sort(iso3c), collapse = ", "),
    herding_mean  = round(mean(herding_mean), 4),
    speed_p90     = round(mean(speed_p90),    4),
    flow_vol      = round(mean(flow_vol),      4),
    sync_global   = round(mean(sync_global),   4),
    .groups = "drop"
  )

message("\n=== Perfil de clusters ===")
print(cluster_profile)

# ── 6. Visualizaciones ────────────────────────────────────────────────────────

# Paleta de colores por cluster
cluster_colors <- c("1" = "#2166ac", "2" = "#d6604d", "3" = "#4dac26", "4" = "#9dac26")

# 6a. PCA biplot de clusters
p_pca <- fviz_cluster(
  km4,
  data          = features_matrix,
  palette       = unname(cluster_colors),
  geom          = "text",
  labelsize     = 10,
  ellipse.type  = "convex",
  repel         = TRUE
) +
  labs(
    title    = "Clusters de comportamiento algorítmico (k=3)",
    subtitle = "PCA sobre: herding_mean, speed_p90, flow_vol, sync_global",
    caption  = "Datos BIS CBS 2000-2024"
  ) +
  theme_minimal(base_size = 11)

ggsave(file.path(FIGURES_DIR, "cluster_pca_biplot.png"),
       p_pca, width = 9, height = 6, dpi = 150)

# 6b. Scatter herding vs velocidad coloreado por cluster
p_scatter <- country_features %>%
  ggplot(aes(x = herding_mean, y = speed_p90,
             color = cluster_k4, label = iso3c)) +
  geom_point(size = 3.5) +
  ggrepel::geom_text_repel(size = 3.2, fontface = "bold") +
  scale_color_manual(values = cluster_colors,
                     labels = paste("Cluster", 1:3)) +
  geom_vline(xintercept = mean(country_features$herding_mean),
             linetype = "dashed", color = "gray60") +
  geom_hline(yintercept = mean(country_features$speed_p90),
             linetype = "dashed", color = "gray60") +
  labs(
    title    = "Herding vs Velocidad de ajuste por país",
    subtitle = "Cuadrante superior derecho = mayor comportamiento algorítmico",
    x        = "Herding promedio (A_herding_mean)",
    y        = "Velocidad de ajuste P90 (A_speed_p90)",
    color    = NULL,
    caption  = "Datos BIS CBS 2000-2024"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(file.path(FIGURES_DIR, "cluster_scatter_herding_speed.png"),
       p_scatter, width = 9, height = 6, dpi = 150)

# 6c. Evolución temporal del herding por cluster
panel_con_cluster <- panel %>%
  left_join(country_features %>% select(iso3c, cluster_k4), by = "iso3c") %>%
  filter(!is.na(cluster_k4))

p_temporal <- panel_con_cluster %>%
  filter(!is.na(A_herding)) %>%
  mutate(fecha = as.Date(paste(year, quarter * 3 - 2, "01", sep = "-"))) %>%
  group_by(cluster_k4, fecha) %>%
  summarise(herding_cluster = mean(A_herding, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = fecha, y = herding_cluster, color = cluster_k4)) +
  geom_line(linewidth = 0.9) +
  geom_smooth(method = "loess", span = 0.3, se = FALSE,
              linetype = "dashed", linewidth = 0.6) +
  scale_color_manual(values = cluster_colors,
                     labels = paste("Cluster", 1:3)) +
  labs(
    title    = "Evolución del herding promedio por cluster (2000-2024)",
    subtitle = "¿Aumentó la sincronía algorítmica con el tiempo?",
    x        = NULL,
    y        = "A_herding promedio",
    color    = NULL,
    caption  = "Línea sólida = promedio; punteada = tendencia LOESS"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(file.path(FIGURES_DIR, "cluster_herding_temporal.png"),
       p_temporal, width = 10, height = 5, dpi = 150)

message("Gráficos guardados: cluster_pca_biplot.png, cluster_scatter_herding_speed.png,")
message("                    cluster_herding_temporal.png")

# ── 7. Guardar asignaciones para usar en estimación ──────────────────────────

write_csv(
  country_features %>% select(iso3c, cluster_k4, herding_mean,
                              speed_p90, flow_vol, sync_global),
  file.path(DATA_INTERIM, "cluster_assignments.csv")
)

message("\nGuardado: data/interim/cluster_assignments.csv")
message("05_clustering_exploration.R completado.")