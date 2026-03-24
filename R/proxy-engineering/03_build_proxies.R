# =============================================================================
# 03_build_proxies.R
# Construcción de proxies algorítmicas A_{it} sobre panel_master
#
# Proxies construidas:
#   A_speed   — z-score del cambio porcentual absoluto (velocidad de ajuste)
#   A_herding — correlación rolling con movimiento global (comportamiento manada)
#
# Input:  data/processed/panel_master.csv
# Output: data/processed/panel_master_proxies.csv
#         data/interim/proxy_diagnostics.csv
# =============================================================================

library(tidyverse)
library(slider)   # para correlación rolling eficiente
library(zoo)

HERE      <- rstudioapi::getActiveProject()
DATA_PROC <- file.path(HERE, "data", "processed")
DATA_INTERIM <- file.path(HERE, "data", "interim")

ROLLING_WINDOW <- 8   # 8 trimestres = 2 años

# ── 1. Cargar panel master ────────────────────────────────────────────────────

panel <- read_csv(file.path(DATA_PROC, "panel_master.csv"),
                  show_col_types = FALSE)

message("Panel cargado: ", nrow(panel), " filas × ", ncol(panel), " columnas")
message("Países: ", n_distinct(panel$iso3c))
message("Período: ", min(panel$year), "Q", min(panel$quarter[panel$year == min(panel$year)]),
        " — ", max(panel$year), "Q", max(panel$quarter[panel$year == max(panel$year)]))

# ── 2. Proxy 1: A_speed ───────────────────────────────────────────────────────
# Z-score país-específico del cambio porcentual absoluto en flujos BIS
# Lógica: los flujos algorítmicos se mueven más rápido y más lejos 
# que la media histórica del propio país.
# Un valor alto = movimiento inusualmente grande para ese país en ese trimestre.

panel <- panel %>%
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(
    abs_delta     = abs(bis_delta_pct),
    mu_abs_delta  = mean(abs_delta, na.rm = TRUE),
    sd_abs_delta  = sd(abs_delta,   na.rm = TRUE),
    A_speed       = (abs_delta - mu_abs_delta) / sd_abs_delta
  ) %>%
  ungroup() %>%
  select(-abs_delta, -mu_abs_delta, -sd_abs_delta)

message("\nA_speed construida — obs no-NA: ", sum(!is.na(panel$A_speed)))

# ── 3. Proxy 2: A_herding ─────────────────────────────────────────────────────
# Correlación rolling (8Q) entre delta_pct del país y el movimiento global
# Lógica: si el país se mueve en sincronía con el mundo, 
# es señal de comportamiento de manada (algorítmico).
# Varía por país Y por tiempo → ideal para el panel.

panel <- panel %>%
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(
    A_herding = slide2_dbl(
      bis_delta_pct,
      bis_global_delta,
      .f = function(x, y) {
        df_tmp <- data.frame(x = x, y = y)
        df_tmp <- na.omit(df_tmp)
        if (nrow(df_tmp) < 6) return(NA_real_)
        cor(df_tmp$x, df_tmp$y)
      },
      .before  = ROLLING_WINDOW - 1,
      .complete = TRUE
    )
  ) %>%
  ungroup()

message("A_herding construida — obs no-NA: ", sum(!is.na(panel$A_herding)))

# ── 4. Rezagos para estimación ────────────────────────────────────────────────
# Usamos A_{i,t-1} para mitigar endogeneidad contemporánea

panel <- panel %>%
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(
    A_speed_lag1   = lag(A_speed,   1),
    A_herding_lag1 = lag(A_herding, 1)
  ) %>%
  ungroup()

# ── 5. Diagnóstico de las proxies ─────────────────────────────────────────────

proxy_diag <- panel %>%
  group_by(iso3c) %>%
  summarise(
    # A_speed
    n_speed        = sum(!is.na(A_speed)),
    speed_mean     = round(mean(A_speed,   na.rm = TRUE), 3),
    speed_sd       = round(sd(A_speed,     na.rm = TRUE), 3),
    # A_herding
    n_herding      = sum(!is.na(A_herding)),
    herding_mean   = round(mean(A_herding, na.rm = TRUE), 3),
    herding_sd     = round(sd(A_herding,   na.rm = TRUE), 3),
    herding_max    = round(max(A_herding,  na.rm = TRUE), 3),
    .groups        = "drop"
  ) %>%
  arrange(desc(herding_mean))

message("\n=== Diagnóstico de proxies por país ===")
print(proxy_diag, n = 20)

# Chequeo de correlación entre proxies (no deberían ser idénticas)
cor_proxies <- cor(
  panel$A_speed, panel$A_herding,
  use = "pairwise.complete.obs"
)
message("\nCorrelación entre A_speed y A_herding: ", round(cor_proxies, 3))
message("(Si es > 0.8 hay redundancia; si es < 0.3 son complementarias)")

# ── 6. Estadísticas descriptivas para el paper ────────────────────────────────

desc_stats <- panel %>%
  select(A_speed, A_herding, bis_delta_pct, bis_vol_adj) %>%
  summarise(across(
    everything(),
    list(
      mean   = ~ round(mean(.,   na.rm = TRUE), 4),
      sd     = ~ round(sd(.,     na.rm = TRUE), 4),
      min    = ~ round(min(.,    na.rm = TRUE), 4),
      median = ~ round(median(., na.rm = TRUE), 4),
      max    = ~ round(max(.,    na.rm = TRUE), 4),
      n      = ~ sum(!is.na(.))
    ),
    .names = "{.col}_{.fn}"
  )) %>%
  pivot_longer(everything(),
               names_to  = c("variable", "stat"),
               names_sep = "_(?=[^_]+$)") %>%
  pivot_wider(names_from = stat, values_from = value)

message("\n=== Estadísticas descriptivas ===")
print(desc_stats)

# ── 7. Guardar ────────────────────────────────────────────────────────────────

write_csv(panel,      file.path(DATA_PROC,    "panel_master_proxies.csv"))
write_csv(proxy_diag, file.path(DATA_INTERIM, "proxy_diagnostics.csv"))

message("\nGuardados:")
message("  data/processed/panel_master_proxies.csv")
message("  data/interim/proxy_diagnostics.csv")
message("\n03_build_proxies.R completado.")