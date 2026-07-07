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
library(here)

DATA_PROC    <- here("data", "processed")
DATA_INTERIM <- here("data", "interim")

ROLLING_WINDOW <- 8   # 8 trimestres = 2 años

# ── 1. Cargar panel master ────────────────────────────────────────────────────

panel <- read_csv(file.path(DATA_PROC, "panel_master_extended.csv"),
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

# ── 3b. Proxy 1 neta: A_speed_net ────────────────────────────────────────────
# Igual que A_speed pero sobre flujos netos (assets - liabilities)
# Captura velocidad de ajuste de la posición neta del país

panel <- panel %>%
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(
    abs_net_delta    = abs(net_delta_pct),
    mu_abs_net_delta = mean(abs_net_delta, na.rm = TRUE),
    sd_abs_net_delta = sd(abs_net_delta,   na.rm = TRUE),
    A_speed_net      = (abs_net_delta - mu_abs_net_delta) / sd_abs_net_delta
  ) %>%
  ungroup() %>%
  select(-abs_net_delta, -mu_abs_net_delta, -sd_abs_net_delta)

message("A_speed_net construida — obs no-NA: ", sum(!is.na(panel$A_speed_net)))

# ── 3c. Proxy 2 neta: A_herding_net ──────────────────────────────────────────
# Correlación rolling entre flujo neto del país y benchmark global neto
# Requiere bis_global_net_delta — columna del lbs_global_delta_net.csv
# que hay que traer al panel_master (ver 02_merge_toledo_bis.R si no está)

panel <- panel %>%
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(
    A_herding_net = slide2_dbl(
      net_delta_pct,
      bis_global_net_delta,
      .f = function(x, y) {
        df_tmp <- data.frame(x = x, y = y)
        df_tmp <- na.omit(df_tmp)
        if (nrow(df_tmp) < 6) return(NA_real_)
        cor(df_tmp$x, df_tmp$y)
      },
      .before   = ROLLING_WINDOW - 1,
      .complete = TRUE
    )
  ) %>%
  ungroup()

message("A_herding_net construida — obs no-NA: ", sum(!is.na(panel$A_herding_net)))



# ── 4. Rezagos para estimación ────────────────────────────────────────────────
# Usamos A_{i,t-1} para mitigar endogeneidad contemporánea

panel <- panel %>%
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(
    A_speed_lag1       = lag(A_speed,       1),
    A_herding_lag1     = lag(A_herding,     1),
    A_speed_net_lag1   = lag(A_speed_net,   1),   # nuevo
    A_herding_net_lag1 = lag(A_herding_net, 1)    # nuevo
  ) %>%
  ungroup()

# ── 5. Diagnóstico de las proxies ─────────────────────────────────────────────

proxy_diag <- panel %>%
  group_by(iso3c) %>%
  summarise(
    n_speed            = sum(!is.na(A_speed)),
    speed_mean         = round(mean(A_speed,       na.rm = TRUE), 3),
    speed_sd           = round(sd(A_speed,         na.rm = TRUE), 3),
    n_speed_net        = sum(!is.na(A_speed_net)),
    speed_net_mean     = round(mean(A_speed_net,   na.rm = TRUE), 3),
    speed_net_sd       = round(sd(A_speed_net,     na.rm = TRUE), 3),
    n_herding          = sum(!is.na(A_herding)),
    herding_mean       = round(mean(A_herding,     na.rm = TRUE), 3),
    herding_sd         = round(sd(A_herding,       na.rm = TRUE), 3),
    herding_max        = round(max(A_herding,      na.rm = TRUE), 3),
    n_herding_net      = sum(!is.na(A_herding_net)),
    herding_net_mean   = round(mean(A_herding_net, na.rm = TRUE), 3),
    herding_net_sd     = round(sd(A_herding_net,   na.rm = TRUE), 3),
    herding_net_max    = round(max(A_herding_net,  na.rm = TRUE), 3),
    .groups            = "drop"
  ) %>%
  arrange(desc(herding_mean))

message("\n=== Diagnóstico de proxies por país ===")
print(proxy_diag, n = 20)

# Correlaciones cruzadas entre las cuatro proxies
cor_matrix <- panel %>%
  select(A_speed, A_speed_net, A_herding, A_herding_net) %>%
  cor(use = "pairwise.complete.obs") %>%
  round(3)

message("\n=== Correlaciones entre proxies ===")
print(cor_matrix)
message("(> 0.8 redundancia | < 0.3 complementarias)")

# ── 6. Estadísticas descriptivas para el paper ────────────────────────────────
desc_stats <- panel %>%
  select(A_speed, A_speed_net, A_herding, A_herding_net,
         bis_delta_pct, net_delta_pct, bis_vol_adj) %>%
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

write_csv(panel,      here("data", "processed", "panel_master_proxies.csv"))
write_csv(proxy_diag, here("data", "interim",   "proxy_diagnostics.csv"))

message("\nGuardados:")
message("  data/processed/panel_master_proxies.csv")
message("  data/interim/proxy_diagnostics.csv")
message("\n03_build_proxies.R completado.")
