# 06_cluster_characterization.R
# Caracterización de clusters con composición sectorial (work760)
# Input:  data/interim/cluster_assignments.csv
#         data/processed/panel_master_proxies_ext.csv
# Output: reports/figures/cluster_flow_composition.png

library(tidyverse)
library(here)

DATA_INTERIM <- here("data", "interim")
DATA_PROC    <- here("data", "processed")
FIGURES_DIR  <- here("reports", "figures")

clusters <- read_csv(here(DATA_INTERIM, "cluster_assignments.csv"),
                     show_col_types = FALSE)

# ── Cargar y preparar panel extendido ─────────────────────────────────────────
panel_ext <- read_csv(here(DATA_PROC, "panel_master_proxies_ext.csv"),
                      show_col_types = FALSE) |>
  filter(year <= 2022) |>
  mutate(
    period_id     = as.integer(factor(paste0(year, "-Q", quarter))),
    Y_equity      = portfolio_equity_usd / 1e9,
    Y_bank        = bank_inflows_760,
    Y_total       = total_inflows_760,
    r_t           = r_t_hf,
    inter_speed   = r_t * A_speed_lag1,
    inter_herding = r_t * A_herding_lag1
  )

# ── Tabla de composición por cluster ──────────────────────────────────────────
cluster_flows <- panel_ext |>
  left_join(clusters |> select(iso3c, cluster_k4), by = "iso3c") |>
  filter(!is.na(cluster_k4)) |>
  group_by(cluster_k4) |>
  summarise(
    n_paises   = n_distinct(iso3c),
    equity_mean = mean(Y_equity, na.rm = TRUE),
    bank_mean   = mean(Y_bank,   na.rm = TRUE),
    total_mean  = mean(Y_total,  na.rm = TRUE),
    bank_share  = mean(Y_bank / Y_total, na.rm = TRUE),
    .groups = "drop"
  )

print(cluster_flows)

# ── Plot: composición sectorial por cluster ───────────────────────────────────
cluster_flows |>
  select(cluster_k4, equity_mean, bank_mean) |>
  pivot_longer(-cluster_k4, names_to = "tipo", values_to = "flujo_medio") |>
  mutate(tipo = recode(tipo,
                       equity_mean = "Portfolio equity (BIS)",
                       bank_mean   = "Bank inflows (work760)"
  )) |>
  ggplot(aes(x = cluster_k4, y = flujo_medio, fill = tipo)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("#2166ac", "#d6604d")) +
  labs(
    title    = "Composición de flujos por cluster",
    subtitle = "Promedio trimestral, muestra 2000–2022",
    x        = "Cluster", y = "USD bn", fill = NULL,
    caption  = "Fuentes: BIS CBS, Avdjiev et al. (2022)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(here(FIGURES_DIR, "cluster_flow_composition.png"),
       width = 8, height = 5, dpi = 150)


message("06_cluster_characterization.R completado.")