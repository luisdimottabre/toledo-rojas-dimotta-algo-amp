# 04c_cluster_characterization.R
# Caracterización de clusters con composición sectorial BIS LBS
#
# Input:  data/interim/cluster_assignments.csv       (EME, k seleccionado en 04b)
#         data/interim/cluster_assignments_ae.csv    (AE, k seleccionado en 04b)
#         data/interim/lbs_panel_clean.csv
# Output: reports/figures/04c_fig_cluster_flow_composition_eme.png
#         reports/figures/04c_fig_cluster_flow_composition_ae.png
#         reports/figures/04c_fig_cluster_nbfi_share.png

library(tidyverse)
library(here)

FIGURES_DIR  <- here("reports", "figures")

clusters_eme <- read_csv(here("data", "interim", "cluster_assignments.csv"),
                          show_col_types = FALSE) |>
  mutate(country_group = "EME", cluster_k4 = as.factor(cluster_k4))

clusters_ae  <- read_csv(here("data", "interim", "cluster_assignments_ae.csv"),
                          show_col_types = FALSE) |>
  mutate(country_group = "AE",  cluster_k4 = as.factor(cluster_k4))

all_clusters <- bind_rows(clusters_eme, clusters_ae)

k_eme <- n_distinct(clusters_eme$cluster_k4)
k_ae  <- n_distinct(clusters_ae$cluster_k4)

# ── Cargar LBS (30 paises con cobertura 2000-2024) ────────────────────────────
lbs <- read_csv(here("data", "interim", "lbs_panel_clean.csv"),
                show_col_types = FALSE) |>
  filter(is_observed, year >= 2000, year <= 2024)

# ── Composición sectorial por pais (promedio 2000-2024) ──────────────────────
country_flows <- lbs |>
  filter(position == "assets") |>
  group_by(iso3c, sector) |>
  summarise(flow_mean = mean(OBS_VALUE, na.rm = TRUE),
            flow_vol  = sd(OBS_VALUE,   na.rm = TRUE),
            .groups   = "drop") |>
  pivot_wider(names_from  = sector,
              values_from = c(flow_mean, flow_vol),
              names_sep   = "_") |>
  mutate(
    nbfi_share = flow_mean_nbfi  / flow_mean_total,
    bank_share = flow_mean_banks / flow_mean_total
  )

# ── Plot helper: composición total/bancos/NBFI por cluster ───────────────────
make_flow_plot <- function(flows_with_cluster, group_label, k_label) {
  flows_with_cluster |>
    select(iso3c, cluster_k4, flow_mean_total, flow_mean_banks, flow_mean_nbfi) |>
    pivot_longer(-c(iso3c, cluster_k4),
                 names_to  = "sector",
                 values_to = "flujo_medio") |>
    mutate(sector = recode(sector,
                           flow_mean_total = "Total",
                           flow_mean_banks = "Bancos",
                           flow_mean_nbfi  = "NBFI")) |>
    group_by(cluster_k4, sector) |>
    summarise(flujo_medio = mean(flujo_medio, na.rm = TRUE), .groups = "drop") |>
    ggplot(aes(x = cluster_k4, y = flujo_medio, fill = sector)) +
    geom_col(position = "dodge") +
    scale_fill_manual(values = c("Total" = "#2166ac",
                                 "Bancos" = "#d6604d",
                                 "NBFI"  = "#4dac26")) +
    labs(
      title    = paste0("Composición de inflows por cluster — ", group_label),
      subtitle = paste0("Promedio trimestral 2000–2024 | Fuente: BIS LBS | k=", k_label),
      x = "Cluster", y = "USD mn", fill = NULL,
      caption  = paste0("Solo paises ", group_label, " con asignación de cluster (n=",
                        n_distinct(flows_with_cluster$iso3c), ")")
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}

# ── Plot 1a: composición EME ──────────────────────────────────────────────────
flows_eme <- country_flows |>
  inner_join(clusters_eme |> select(iso3c, cluster_k4), by = "iso3c")

ggsave(here(FIGURES_DIR, "04c_fig_cluster_flow_composition_eme.png"),
       make_flow_plot(flows_eme, "EME", k_eme),
       width = 8, height = 5, dpi = 150)
message("Guardado: 04c_fig_cluster_flow_composition_eme.png")

# ── Plot 1b: composición AE ───────────────────────────────────────────────────
flows_ae <- country_flows |>
  inner_join(clusters_ae |> select(iso3c, cluster_k4), by = "iso3c")

ggsave(here(FIGURES_DIR, "04c_fig_cluster_flow_composition_ae.png"),
       make_flow_plot(flows_ae, "AE", k_ae),
       width = 8, height = 5, dpi = 150)
message("Guardado: 04c_fig_cluster_flow_composition_ae.png")

# ── Plot 2: NBFI share 2013-2024 por pais (N=30, distinguiendo AE/EME) ────────
# Se filtra 2013-2024 para coincidir con la cobertura completa de NBFI en LBS.
lbs_nbfi <- read_csv(here("data", "interim", "lbs_panel_clean.csv"),
                     show_col_types = FALSE) |>
  filter(is_observed, year >= 2013, year <= 2024, position == "assets") |>
  group_by(iso3c, sector) |>
  summarise(flow_mean = mean(OBS_VALUE, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = sector, values_from = flow_mean, names_prefix = "mean_") |>
  mutate(nbfi_share_2013 = mean_nbfi / mean_total) |>
  left_join(all_clusters |> select(iso3c, country_group), by = "iso3c")

p_nbfi <- lbs_nbfi |>
  filter(!is.na(nbfi_share_2013), !is.na(country_group)) |>
  mutate(iso3c = fct_reorder(iso3c, nbfi_share_2013)) |>
  ggplot(aes(x = iso3c, y = nbfi_share_2013, fill = country_group)) +
  geom_col() +
  scale_fill_manual(values = c("EME" = "#2166ac", "AE" = "#f4a261"),
                    labels = c(sprintf("EME (n=%d)", sum(all_clusters$country_group=="EME")),
                               sprintf("AE (n=%d)",  sum(all_clusters$country_group=="AE")))) +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  labs(
    title    = "Participación NBFI en inflows totales por pais",
    subtitle = "Promedio 2013–2024 (período con cobertura NBFI completa en BIS LBS)",
    x        = NULL, y = "NBFI share (%)", fill = NULL,
    caption  = sprintf("Fuente: BIS LBS. NBFI = hedge funds, fondos de inversión, SPVs. N=%d paises.",
                       nrow(lbs_nbfi |> filter(!is.na(nbfi_share_2013), !is.na(country_group))))
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(here(FIGURES_DIR, "04c_fig_cluster_nbfi_share.png"),
       p_nbfi, width = 8, height = 7, dpi = 150)
message("Guardado: 04c_fig_cluster_nbfi_share.png")

message("04c_cluster_characterization.R completado.")
