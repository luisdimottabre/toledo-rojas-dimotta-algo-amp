# =============================================================================
# 5b_ofr_currency_futures.R
# Evidencia de mecanismo: posicionamiento de Leveraged Funds en futuros de
# moneda EM (BRL, MXN, ZAR) alrededor de anuncios del FOMC.
#
# FUENTE: Office of Financial Research (OFR) Hedge Fund Monitor API.
# API pública, sin token. Base URL: https://data.financialresearch.gov/hf/v1
# Dataset: tff (CFTC Traders in Financial Futures), ya procesado por el OFR.
#
# QUÉ APORTA ESTE SCRIPT
# ----------------------
# Los scripts 15_cot_mechanism.R y sus extensiones miden posicionamiento
# AGREGADO sobre EMEs como clase de activo (futuro MSCI EM #244042).
# Este script mide posicionamiento PAÍS-ESPECÍFICO en la moneda local,
# que es una serie genuinamente distinta por país. BRL ≠ MXN ≠ ZAR.
# Eso elimina el problema de identificación del shift-share: la variación
# cross-country es real, no una serie temporal reescalada.
#
# SERIES (ya en notional USD, sin necesidad de multiplicar por tamaño de contrato):
#   TFF-LF_BR_NET_POSITION → Lev. Funds: posición neta BRL (USD)
#   TFF-LF_PE_NET_POSITION → Lev. Funds: posición neta MXN (USD)
#   TFF-LF_RA_NET_POSITION → Lev. Funds: posición neta ZAR (USD)
#
# COBERTURA TFF VERIFICADA (via cot_00_verificar_monedas.py):
#   BRL: 2011Q2 → presente  (~700 semanas)
#   MXN: 2006Q2 → presente  (~1000 semanas)
#   ZAR: 2017Q1 → presente  (~400 semanas; gaps menores en 2018-2019)
#
# ROL EN EL PAPER
# ---------------
# Corroboración de mecanismo en 3 estudios de caso (N=3, no un panel).
# NO reemplaza las proxies BIS. Testea si los Leveraged Funds ajustan su
# exposición en monedas EM de forma consistente con el canal de herding:
# reacción sincronizada, de mayor magnitud en shocks contractivos.
#
# CONVENCIÓN DE SIGNOS
# --------------------
# r_t = -r_t_hf → positivo = expansivo. Idéntica a 05/08/15.
# delta_net_norm: positivo = LF compraron la moneda EM post-FOMC (bullish EM).
#                Negativo  = LF vendieron (salida de EM).
# Predicción del mecanismo: shocks contractivos (r_t < 0) → delta_net_norm < 0.
#
# Input:  data/processed/panel_master_proxies_ext.csv  (para r_t y fechas FOMC)
# Output: data/external/ofr_currency_futures_weekly.csv
#         data/external/ofr_fomc_deltas.csv
#         reports/figures/16_tabla_fomc_deltas.png
#         reports/figures/16_figura_posiciones.png
# =============================================================================

library(tidyverse)
library(httr)
library(jsonlite)
library(fixest)
library(gt)
library(here)

DATA_PROC   <- here("data", "processed")
DATA_EXT    <- here("data", "external")
FIGURES_DIR <- here("reports", "figures")

OFR_BASE    <- "https://data.financialresearch.gov/hf/v1"

# ── 1. Función de descarga OFR ────────────────────────────────────────────────
# Descarga una serie del OFR HFM API y devuelve un tibble (date, value).
# El JSON de retorno tiene la estructura: lista de vectores [fecha, valor].
# Si la estructura cambia, el mensaje de error imprime el raw para diagnóstico.
ofr_get_series <- function(mnemonic,
                           start_date  = "2006-01-01",
                           end_date    = Sys.Date(),
                           periodicity = "W") {
  url <- modify_url(
    paste0(OFR_BASE, "/series/timeseries/"),
    query = list(
      mnemonic     = mnemonic,
      start_date   = as.character(start_date),
      end_date     = as.character(end_date),
      periodicity  = periodicity,
      remove_nulls = "true"
    )
  )
  
  resp <- GET(url, timeout(30))
  
  if (http_error(resp)) {
    stop(sprintf("OFR API error %d para '%s': %s",
                 status_code(resp), mnemonic,
                 content(resp, "text", encoding = "UTF-8")))
  }
  
  raw    <- content(resp, "text", encoding = "UTF-8")
  parsed <- fromJSON(raw, simplifyVector = FALSE)
  # ── FIX: la API devuelve directamente [[fecha, valor], ...]
  #    sin wrapper "aggregation". parsed ES la lista de pares.
  agg <- parsed
  
  tibble(
    date  = as.Date(map_chr(agg, ~ .x[[1]])),
    value = map_dbl(agg, ~ if (is.null(.x[[2]]) || is.na(.x[[2]])) NA_real_
                    else as.numeric(.x[[2]]))
  )
}

# ── 2. Descargar las tres series ──────────────────────────────────────────────
SERIES <- tribble(
  ~iso3c, ~mnemonic,                ~label,
  "BRL",  "TFF-LF_BR_NET_POSITION", "Brazilian Real",
  "MXN",  "TFF-LF_PE_NET_POSITION", "Mexican Peso",
  "ZAR",  "TFF-LF_RA_NET_POSITION", "South African Rand"
)

message("Descargando series OFR TFF...")
weekly_raw <- SERIES %>%
  mutate(
    data = map(mnemonic, function(m) {
      message("  Descargando: ", m)
      ofr_get_series(m, start_date = "2006-01-01")
    })
  ) %>%
  select(iso3c, label, data) %>%
  unnest(data) %>%
  rename(lev_net_usd = value)

message("Descarga completa.")
message("  Filas totales: ", nrow(weekly_raw))
message("  Rango: ", min(weekly_raw$date), " a ", max(weekly_raw$date))

# Resumen de cobertura por moneda
weekly_raw %>%
  group_by(iso3c) %>%
  summarise(
    primer_dato = min(date),
    ultimo_dato = max(date),
    n_semanas   = n(),
    n_na        = sum(is.na(lev_net_usd))
  ) %>%
  print()

# ── 3. Normalizar por rango histórico (comparable entre monedas) ──────────────
# OFR ya da notional USD, pero BRL >> ZAR en escala absoluta.
# Normalizar por SD del período completo para comparar magnitudes.
# Guardamos también la versión raw para el CSV de exportación.

weekly <- weekly_raw %>%
  group_by(iso3c) %>%
  arrange(date) %>%
  mutate(
    lev_net_norm = (lev_net_usd - mean(lev_net_usd, na.rm = TRUE)) /
      sd(lev_net_usd, na.rm = TRUE)
  ) %>%
  ungroup()

# ── 3b. Cargar MSCI EM y normalizar igual que las monedas ─────────────────────
# NOTA: este bloque debe ir DESPUÉS de que `weekly` esté definido (arriba).
# Antes vivía entre el comentario de ofr_get_series() y su definición real,
# lo que rompía el script en sesión limpia (`weekly` no existía todavía).
msci_path <- file.path(DATA_EXT, "cot_msci_em_weekly.csv")
stopifnot(file.exists(msci_path))

msci_weekly <- read_csv(msci_path, show_col_types = FALSE) |>
  rename(date = 1) |>                          # primera columna es la fecha
  mutate(date = as.Date(date)) |>
  filter(!is.na(Lev_Money_net), !is.na(oi)) |>
  mutate(
    lev_net_norm = (Lev_Money_net / oi),        # fracción del OI (raw)
    lev_net_norm = (lev_net_norm - mean(lev_net_norm, na.rm = TRUE)) /
      sd(lev_net_norm, na.rm = TRUE),  # z-score, misma escala que FX
    iso3c = "MSCI_EM"
  ) |>
  select(date, iso3c, lev_net_norm)

message("MSCI EM semanal cargado: ", nrow(msci_weekly), " semanas (",
        min(msci_weekly$date), " a ", max(msci_weekly$date), ")")

# Unir con las monedas para el gráfico y correlaciones
weekly_all <- bind_rows(weekly |> select(date, iso3c, lev_net_norm),
                        msci_weekly)

# ── 4. Guardar serie semanal ──────────────────────────────────────────────────
weekly_path <- file.path(DATA_EXT, "ofr_currency_futures_weekly.csv")
write_csv(weekly, weekly_path)
message("Serie semanal guardada: ", weekly_path)

# ── 5. Identificar semanas FOMC desde el panel ────────────────────────────────
# El panel maestro tiene r_t_hf (sorpresa de política monetaria de alta
# frecuencia) con valor non-NA solo en trimestres con reunión FOMC.
# Para el event-study semanal necesitamos las FECHAS exactas de cada FOMC.
# Las leemos del pipeline COT (cot_fomc_events.csv) si existe; si no,
# las extraemos del panel como fechas de trimestre (aproximación).

# ── 5. Fechas FOMC y shock ────────────────────────────────────────────────────
fomc_events_path <- file.path(DATA_EXT, "cot_fomc_events.csv")

if (file.exists(fomc_events_path)) {
  # Opción A: 5a ya calculó r_t y shock_type por evento — usarlos directamente
  fomc_info <- read_csv(fomc_events_path, show_col_types = FALSE) |>
    mutate(fomc_date = as.Date(fomc_date)) |>
    distinct(fomc_date, r_t, shock_type) |>
    filter(!is.na(shock_type))
  fomc_dates <- fomc_info |> distinct(fomc_date)
  message("Opción A — fechas FOMC exactas: ", nrow(fomc_dates), " eventos")
} else {
  # Opción B: aproximación trimestral (un r_t por trimestre)
  message("cot_fomc_events.csv no encontrado. Usando fechas del panel (aprox.).")
  panel_raw <- read_csv(file.path(DATA_PROC, "panel_master_proxies_ext.csv"),
                        show_col_types = FALSE)
  fomc_info <- panel_raw |>
    distinct(date, r_t_hf) |>
    filter(!is.na(r_t_hf), r_t_hf != 0) |>
    mutate(
      fomc_date  = date,
      r_t        = -r_t_hf,
      shock_type = if_else(r_t > 0, "Expansivo", "Contractivo")
    ) |>
    select(fomc_date, r_t, shock_type)
  fomc_dates <- fomc_info |> distinct(fomc_date)
}

# ── 6. Calcular delta alrededor de cada FOMC ──────────────────────────────────
# Para cada reunión FOMC con fecha d_fomc:
#   pre  = observación semanal más reciente con date <= d_fomc
#   post = primera observación semanal con date  >  d_fomc
#   delta_norm = lev_net_norm(post) - lev_net_norm(pre)
#
# delta > 0: LF compraron la moneda EM post-FOMC (bullish EM)
# delta < 0: LF vendieron (salida de EM)

compute_fomc_deltas <- function(weekly_df, fomc_df) {
  fomc_df %>%
    crossing(iso3c = unique(weekly_df$iso3c)) %>%
    mutate(
      pre_row = map2(fomc_date, iso3c, function(d, iso) {
        weekly_df %>%
          filter(iso3c == iso, !is.na(lev_net_norm), date <= d) %>%
          slice_tail(n = 1)
      }),
      post_row = map2(fomc_date, iso3c, function(d, iso) {
        weekly_df %>%
          filter(iso3c == iso, !is.na(lev_net_norm), date > d) %>%
          slice_head(n = 1)
      }),
      pre_val  = map_dbl(pre_row,  ~ if (nrow(.x) == 0) NA_real_ else .x$lev_net_norm),
      post_val = map_dbl(post_row, ~ if (nrow(.x) == 0) NA_real_ else .x$lev_net_norm),
      delta    = post_val - pre_val
    ) %>%
    select(fomc_date, iso3c, pre_val, post_val, delta) %>%
    filter(!is.na(delta))
}

message("Calculando deltas FOMC (puede tardar ~30 seg)...")
fomc_deltas_raw <- compute_fomc_deltas(weekly, fomc_dates)

# Agregar clasificación del shock
# NOTA INFERENCIA: varios FOMC caen en el mismo trimestre y heredan el mismo
# r_t/shock_type (el panel solo tiene un r_t por trimestre — ver 5a_fomc_events.R
# sección 5). Tratar cada FOMC como observación independiente sobrestima los
# grados de libertad (pseudo-replicación). Agregamos "quarter" para clusterizar
# los tests de diferencia de medias en las secciones 7-8.
fomc_deltas <- fomc_deltas_raw |>
  left_join(fomc_info, by = "fomc_date") |>
  filter(!is.na(shock_type)) |>
  mutate(quarter = lubridate::floor_date(fomc_date, "quarter"))

message("Deltas calculados: ", nrow(fomc_deltas), " eventos × moneda (",
        n_distinct(fomc_deltas$quarter), " trimestres distintos — ",
        "ese es el N efectivo para inferencia, no n_eventos)")

# Guardar eventos individuales
deltas_path <- file.path(DATA_EXT, "ofr_fomc_deltas.csv")
write_csv(fomc_deltas, deltas_path)
message("Eventos guardados: ", deltas_path)

# ── 7. Tabla de resultados: media delta por tipo de shock ─────────────────────
# Solo descriptivos (media/SD, N eventos y N trimestres). NO se reporta
# t_stat/p_value a nivel evento: asumiría independencia entre FOMCs del mismo
# trimestre, que no se cumple (ver nota en sección 6). La inferencia formal
# cluster-robust está en la sección 8.
tabla_deltas <- fomc_deltas %>%
  group_by(iso3c, shock_type) %>%
  summarise(
    n_eventos    = n(),
    n_trimestres = n_distinct(quarter),
    delta_mean   = mean(delta, na.rm = TRUE),
    delta_sd     = sd(delta,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(iso3c, shock_type)

print(tabla_deltas)

tabla_deltas_gt <- tabla_deltas %>%
  gt() %>%
  fmt_number(columns = c(delta_mean, delta_sd), decimals = 3) %>%
  tab_header(
    title    = "Deltas de posicionamiento LF alrededor del FOMC",
    subtitle = "Por moneda/instrumento y tipo de shock — descriptivos (ver test cluster-robust en consola)"
  )

gtsave(tabla_deltas_gt, file.path(FIGURES_DIR, "16_tabla_fomc_deltas.png"))
message("Tabla guardada: reports/figures/16_tabla_fomc_deltas.png")

# ── 8. Test de diferencia: contractivo vs expansivo (cluster-robust) ─────────
# feols(delta ~ shock_type, cluster = ~quarter) en vez de t.test a nivel
# evento: varios FOMC comparten trimestre (mismo r_t), así que clusterizamos
# por trimestre para no subestimar los SE (pseudo-replicación, sección 6).
# N efectivo = n_trimestres, no n_eventos.
message("\n=== TEST: delta_contractivo - delta_expansivo (cluster-robust por trimestre) ===")
map_dfr(unique(fomc_deltas$iso3c), function(iso) {
  df_iso <- fomc_deltas |>
    filter(iso3c == iso) |>
    mutate(shock_type = factor(shock_type, levels = c("Expansivo", "Contractivo")))

  n_contr <- sum(df_iso$shock_type == "Contractivo")
  n_expan <- sum(df_iso$shock_type == "Expansivo")
  n_q     <- n_distinct(df_iso$quarter)

  if (n_contr < 2 || n_expan < 2 || n_q < 2) {
    return(tibble(iso3c = iso, n_contr = n_contr, n_expan = n_expan,
                  n_trimestres = n_q, diff_means = NA_real_, p_value = NA_real_))
  }

  mod <- feols(delta ~ shock_type, data = df_iso, cluster = ~quarter)
  tibble(
    iso3c        = iso,
    n_contr      = n_contr,
    n_expan      = n_expan,
    n_trimestres = n_q,
    diff_means   = coef(mod)[["shock_typeContractivo"]],
    p_value      = pvalue(mod)[["shock_typeContractivo"]]
  )
}) |>
  print()

# ── 9. Correlación entre monedas (test de sincronía / herding) ────────────────
# ── CORRELACIONES: las 4 series ───────────────────────────────────────────────
# Primero calcular deltas MSCI EM con la misma función
fomc_deltas_msci <- compute_fomc_deltas(msci_weekly, fomc_dates) |>
  left_join(fomc_info, by = "fomc_date") |>
  filter(!is.na(shock_type)) |>
  rename(delta_msci = delta) |>
  select(fomc_date, shock_type, delta_msci)

# Unir con los deltas de monedas
delta_wide_all <- fomc_deltas |>
  select(fomc_date, iso3c, delta, shock_type) |>
  pivot_wider(names_from = iso3c, values_from = delta) |>
  left_join(fomc_deltas_msci |> select(fomc_date, delta_msci),
            by = "fomc_date")

message("\n=== CORRELACIÓN ENTRE LAS 4 SERIES (global) ===")
delta_wide_all |>
  select(MSCI_EM = delta_msci, BRL, MXN, ZAR) |>
  cor(use = "pairwise.complete.obs") |>
  round(3) |>
  print()

for (st in c("Contractivo", "Expansivo")) {
  message(sprintf("\nCorrelación durante shocks %s:", st))
  delta_wide_all |>
    filter(shock_type == st) |>
    select(MSCI_EM = delta_msci, BRL, MXN, ZAR) |>
    cor(use = "pairwise.complete.obs") |>
    round(3) |>
    print()
}

# ── 10. Figura: posiciones semanales normalizadas ─────────────────────────────
# Líneas de tiempo con sombreado de períodos contractivos.
# ── FIGURA: las 4 series ──────────────────────────────────────────────────────
fig_posiciones <- weekly_all |>
  filter(!is.na(lev_net_norm)) |>
  mutate(iso3c = factor(iso3c, levels = c("MSCI_EM", "BRL", "MXN", "ZAR"))) |>
  ggplot(aes(x = date, y = lev_net_norm, color = iso3c, linewidth = iso3c)) +
  geom_line(alpha = 0.85) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  scale_color_manual(
    values = c("MSCI_EM" = "#1a1a1a",
               "BRL"     = "#2166ac",
               "MXN"     = "#d6604d",
               "ZAR"     = "#4dac26"),
    labels = c("MSCI_EM" = "MSCI EM Index (agregado)",
               "BRL"     = "Real (BRL)",
               "MXN"     = "Peso (MXN)",
               "ZAR"     = "Rand (ZAR)")
  ) +
  scale_linewidth_manual(
    values = c("MSCI_EM" = 1.2, "BRL" = 0.6, "MXN" = 0.6, "ZAR" = 0.6),
    guide = "none"
  ) +
  labs(
    title    = "Posición neta de Leveraged Funds — MSCI EM y monedas EM",
    subtitle = "Z-score por SD histórico | Fuente: CFTC TFF / OFR Hedge Fund Monitor",
    x = NULL, y = "Posición neta (z-score)", color = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(file.path(FIGURES_DIR, "16_figura_posiciones.png"),
       fig_posiciones, width = 10, height = 4.5, dpi = 150)
message("Figura guardada: reports/figures/16_figura_posiciones.png")

message("\n5b_ofr_currency_futures.R completado.")