# 04c_cluster_characterization.R
# Caracterización de clusters con composición sectorial — fuente BIS LBS
# Input:  data/interim/cluster_assignments.csv
#         data/interim/lbs_panel_clean.csv    ← reemplaza panel_master_proxies_ext
# Output: reports/figures/cluster_flow_composition.png
#         reports/figures/cluster_nbfi_share.png

library(tidyverse)
library(here)

DATA_INTERIM <- here("data", "interim")
FIGURES_DIR  <- here("reports", "figures")

clusters <- read_csv(here("data", "interim", "cluster_assignments.csv"),
                     show_col_types = FALSE)

# ── Cargar LBS completo (35 países) ──────────────────────────────────────────
lbs <- read_csv(here("data", "interim", "lbs_panel_clean.csv"),
                show_col_types = FALSE) |>
  filter(is_observed, year >= 2000, year <= 2024)

# ── Composición sectorial por país (colapsar tiempo) ─────────────────────────
country_flows <- lbs |>
  filter(position == "assets") |>        # inflows
  group_by(iso3c, sector) |>
  summarise(
    flow_mean = mean(OBS_VALUE, na.rm = TRUE),
    flow_vol  = sd(OBS_VALUE,  na.rm = TRUE),
    .groups   = "drop"
  ) |>
  pivot_wider(names_from  = sector,
              values_from = c(flow_mean, flow_vol),
              names_sep   = "_") |>
  mutate(
    nbfi_share  = flow_mean_nbfi  / flow_mean_total,
    bank_share  = flow_mean_banks / flow_mean_total
  )

# ── Join con clusters (20 países con asignación) ─────────────────────────────
# Los 15 países adicionales aparecen como NA en cluster_k4 — útiles como
# referencia descriptiva pero no entran a la estimación

country_flows <- country_flows |>
  left_join(clusters |> select(iso3c, cluster_k4), by = "iso3c") |>
  mutate(en_panel = !is.na(cluster_k4))

# ── Plot 1: composición total/banks/NBFI por cluster ─────────────────────────
p_composicion <- country_flows |>
  filter(en_panel) |>
  select(iso3c, cluster_k4, flow_mean_total, flow_mean_banks, flow_mean_nbfi) |>
  pivot_longer(-c(iso3c, cluster_k4),
               names_to  = "sector",
               values_to = "flujo_medio") |>
  mutate(sector = recode(sector,
                         flow_mean_total = "Total",
                         flow_mean_banks = "Bancos",
                         flow_mean_nbfi  = "NBFI"
  )) |>
  group_by(cluster_k4, sector) |>
  summarise(flujo_medio = mean(flujo_medio, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(x = cluster_k4, y = flujo_medio, fill = sector)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("Total" = "#2166ac",
                               "Bancos" = "#d6604d",
                               "NBFI"  = "#4dac26")) +
  labs(
    title    = "Composición de inflows por cluster",
    subtitle = "Promedio trimestral 2000–2024 | Fuente: BIS LBS",
    x        = "Cluster", y = "USD mn", fill = NULL,
    caption  = "Solo países con asignación de cluster (n=20)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(here(FIGURES_DIR, "04c_fig_cluster_flow_composition.png"),
       p_composicion, width = 8, height = 5, dpi = 150)

# ── Plot 2: NBFI share por país (todos los 35) ────────────────────────────────
# Muestra la penetración algorítmica relativa — ordenado de mayor a menor
p_nbfi <- country_flows |>
  filter(!is.na(nbfi_share)) |>
  mutate(
    iso3c   = fct_reorder(iso3c, nbfi_share),
    en_panel = factor(en_panel,
                      levels = c(TRUE, FALSE),
                      labels = c("En panel estimación", "Solo descriptivo"))
  ) |>
  ggplot(aes(x = iso3c, y = nbfi_share, fill = en_panel)) +
  geom_col() +
  scale_fill_manual(values = c("En panel estimación" = "#2166ac",
                               "Solo descriptivo"    = "#aec7e8")) +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  labs(
    title    = "Participación NBFI en inflows totales por país",
    subtitle = "Promedio 2013–2024 (período con cobertura NBFI completa)",
    x        = NULL, y        = "NBFI share (%)", fill = NULL,
    caption  = "Fuente: BIS LBS. NBFI = hedge funds, fondos de inversión, SPVs"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(here(FIGURES_DIR, "04c_fig_cluster_nbfi_share.png"),
       p_nbfi, width = 8, height = 7, dpi = 150)

message("Guardados: cluster_flow_composition.png, cluster_nbfi_share.png")
message("06_cluster_characterization.R completado.")