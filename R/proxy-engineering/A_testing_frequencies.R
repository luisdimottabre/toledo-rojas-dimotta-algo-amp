# =============================================================================
# A_testing_frequencies.R
# Tests diagnósticos: ¿pueden los datos trimestrales identificar
# amplificación algorítmica de shocks de alta frecuencia?
#
# Cuatro tests:
#   T1 — Descomposición de varianza de las proxies (between vs. within país)
#   T2 — Efecto directo de r_t sobre Y sin interacciones
#   T3 — Validez de las proxies: correlación con VIX y picos en crisis conocidas
#   T4 — Estructura de Y: autocorrelación y varianza within
#
# Output: reports/figures/tabla_freq_tests.png
# =============================================================================

library(tidyverse)
library(fixest)
library(modelsummary)
library(gt)
library(here)

DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")

panel_raw <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                      show_col_types = FALSE) %>%
  mutate(
    Y         = portfolio_equity_usd_q / 1e9,
    r_t       = -r_t_hf,
    period_id = factor(paste0(year, "-Q", quarter)),
    crisis_d  = as.integer(vix > 30)
  )

panel <- panel_raw %>% filter(!is.na(Y), !is.na(r_t), country_group == "EME")

results <- list()   # acumula todas las filas de la tabla final


# ── T1: Descomposición de varianza ────────────────────────────────────────────
# Pregunta: ¿cuánta variación en A_speed y A_herding es within-country (temporal)
# versus between-country (estructural)?
# Criterio: within_pct < 30% → proxy es casi FE de país → no identificable.

variance_decomp <- function(x, id, var_name) {
  df <- tibble(x = x, id = id) %>% filter(!is.na(x))
  grand_mean  <- mean(df$x)
  country_means <- df %>% group_by(id) %>% summarise(m = mean(x))
  between_var <- var(country_means$m)
  within_var  <- df %>%
    left_join(country_means, by = "id") %>%
    mutate(dev = x - m) %>%
    summarise(v = var(dev)) %>%
    pull(v)
  total_var <- var(df$x)
  
  tibble(
    test        = "T1 — Varianza de proxies",
    variable    = var_name,
    metrica     = "% varianza within-país (temporal)",
    valor       = round(within_var / total_var * 100, 1),
    criterio    = "< 30% → proxy es casi FE de país → no identificable",
    diagnostico = if_else(within_var / total_var * 100 < 30,
                          "⚠ PROBLEMA", "OK")
  )
}

results[["t1_speed"]]   <- variance_decomp(panel$A_speed_lag1,
                                           panel$iso3c, "A_speed_lag1")
results[["t1_herding"]] <- variance_decomp(panel$A_herding_lag1,
                                           panel$iso3c, "A_herding_lag1")
results[["t1_Y"]]       <- variance_decomp(panel$Y,
                                           panel$iso3c, "Y (flujos equity)")


# ── T2: Efecto directo de r_t sobre Y ─────────────────────────────────────────
# Pregunta: ¿el shock monetario tiene efecto significativo sobre Y
# antes de agregar cualquier proxy algorítmica?
# Criterio: p > 0.10 → el canal básico no es identificable con estos datos.
# Si esto falla, todo lo que viene después (interacciones) es ruido sobre ruido.

m_fe_pais <- feols(Y ~ r_t | iso3c, data = panel, cluster = ~iso3c)

extract_rt <- function(m, label) {
  cf  <- coef(m)["r_t"]
  se  <- sqrt(diag(vcov(m)))["r_t"]
  pv  <- 2 * pnorm(-abs(cf / se))
  tibble(
    test        = "T2 — Efecto directo r_t → Y",
    variable    = label,
    metrica     = "p-valor de r_t",
    valor       = round(pv, 3),
    criterio    = "p > 0.10 → canal básico no identificable",
    diagnostico = if_else(pv > 0.10, "⚠ PROBLEMA", "OK")
  )
}

results[["t2_fe"]] <- extract_rt(m_fe_pais, "FE país")


# ── T3: Validez de las proxies ─────────────────────────────────────────────────
# Pregunta: ¿A_speed y A_herding se comportan como proxies de actividad
# algorítmica? Tres sub-tests:
#   T3a — Correlación con VIX (alta corr → proxy ≈ VIX → colinealidad)
#   T3b — Pico en 2020Q1 (crisis de liquidez conocida)
#   T3c — Diferencia entre países desarrollados y frontera

# T3a — Correlación con VIX
corr_speed   <- cor(panel$A_speed_lag1,   panel$vix, use = "complete.obs")
corr_herding <- cor(panel$A_herding_lag1, panel$vix, use = "complete.obs")

results[["t3a_speed"]] <- tibble(
  test        = "T3a — Correlación proxy-VIX",
  variable    = "A_speed_lag1",
  metrica     = "Pearson con VIX",
  valor       = round(corr_speed, 3),
  criterio    = "> 0.50 → proxy ≈ VIX (colinealidad); < 0.15 → proxy no mide actividad",
  diagnostico = case_when(
    abs(corr_speed) > 0.50 ~ "⚠ COLINEALIDAD",
    abs(corr_speed) < 0.15 ~ "⚠ SIN SEÑAL",
    TRUE                   ~ "OK"
  )
)
results[["t3a_herding"]] <- tibble(
  test        = "T3a — Correlación proxy-VIX",
  variable    = "A_herding_lag1",
  metrica     = "Pearson con VIX",
  valor       = round(corr_herding, 3),
  criterio    = "> 0.50 → proxy ≈ VIX (colinealidad); < 0.15 → proxy no mide actividad",
  diagnostico = case_when(
    abs(corr_herding) > 0.50 ~ "⚠ COLINEALIDAD",
    abs(corr_herding) < 0.15 ~ "⚠ SIN SEÑAL",
    TRUE                     ~ "OK"
  )
)

# T3b — Pico en 2020Q1 (crisis de liquidez algorítmica conocida)
# Usa A_speed contemporáneo (sin rezago): el evento ocurrió en 2020Q1 y
# queremos verificar que el proxy lo captura en ese mismo trimestre.
# A_speed_lag1 en 2020Q1 es el valor de 2019Q4 → no prueba la crisis.
crisis_speed <- panel_raw %>%
  filter(country_group == "EME") %>%
  group_by(year, quarter) %>%
  summarise(A_speed_mean = mean(A_speed, na.rm = TRUE), .groups = "drop")

val_2020q1   <- crisis_speed %>%
  filter(year == 2020, quarter == 1) %>% pull(A_speed_mean)
val_2019_avg <- crisis_speed %>%
  filter(year == 2019) %>% summarise(m = mean(A_speed_mean)) %>% pull(m)

pico_ratio <- if (length(val_2020q1) > 0 && !is.na(val_2019_avg)) {
  round(val_2020q1 / abs(val_2019_avg), 2)
} else { NA_real_ }

results[["t3b"]] <- tibble(
  test        = "T3b — Pico en crisis conocida",
  variable    = "A_speed (contemporáneo)",
  metrica     = "A_speed 2020Q1 / promedio 2019 (ratio)",
  valor       = pico_ratio,
  criterio    = "< 1.5 → proxy no reacciona en crisis de liquidez conocida",
  diagnostico = if_else(!is.na(pico_ratio) & pico_ratio >= 1.5,
                        "OK", "⚠ PROBLEMA")
)

# T3c — ¿Países más desarrollados tienen A_speed más alta en promedio?
# Mercados emergentes más desarrollados (proxy de mercado más profundo):
desarrollados <- c("BRA", "MEX", "ZAF", "TUR", "POL")
frontera      <- c("NGA", "VNM", "KEN")

mean_dev <- panel %>%
  filter(iso3c %in% desarrollados) %>%
  summarise(m = mean(A_speed_lag1, na.rm = TRUE)) %>% pull(m)
mean_fro <- panel %>%
  filter(iso3c %in% frontera) %>%
  summarise(m = mean(A_speed_lag1, na.rm = TRUE)) %>% pull(m)

ratio_dev <- round(mean_dev / abs(mean_fro), 2)

results[["t3c"]] <- tibble(
  test        = "T3c — Diferencia por desarrollo de mercado",
  variable    = "A_speed_lag1",
  metrica     = "Media emergentes / Media frontera",
  valor       = ratio_dev,
  criterio    = "≈ 1 → proxy no discrimina por profundidad de mercado",
  diagnostico = if_else(abs(ratio_dev - 1) > 0.3, "OK", "⚠ PROBLEMA")
)


# ── T4: Estructura de Y ────────────────────────────────────────────────────────
# Pregunta: ¿los flujos trimestrales tienen suficiente movimiento temporal
# para detectar el efecto de un shock que ocurre en minutos?
# T4a — Autocorrelación within-país de Y
# T4b — % varianza within-país de Y (ya calculada en T1, la extendemos)

autocorr_by_country <- panel %>%
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(Y_lag = lag(Y)) %>%
  summarise(ac = cor(Y, Y_lag, use = "complete.obs"), .groups = "drop")

mean_ac <- mean(autocorr_by_country$ac, na.rm = TRUE)
sd_ac   <- sd(autocorr_by_country$ac,   na.rm = TRUE)

results[["t4a"]] <- tibble(
  test        = "T4a — Autocorrelación de Y within-país",
  variable    = "Y (flujos equity)",
  metrica     = "Autocorrelación media (± SD)",
  valor       = round(mean_ac, 3),
  criterio    = "> 0.70 → Y es muy persistente; modelo necesita Y_{t-1} como control",
  diagnostico = if_else(mean_ac > 0.70, "⚠ ESPECIFICACIÓN", "OK")
)

# T4b — Razón señal/ruido: SD within vs SD total de Y
sd_within <- panel %>%
  group_by(iso3c) %>%
  mutate(Y_dm = Y - mean(Y, na.rm = TRUE)) %>%
  ungroup() %>%
  summarise(sd = sd(Y_dm, na.rm = TRUE)) %>% pull(sd)

sd_total <- sd(panel$Y, na.rm = TRUE)

results[["t4b"]] <- tibble(
  test        = "T4b — Razón señal/ruido de Y",
  variable    = "Y (flujos equity)",
  metrica     = "SD within / SD total",
  valor       = round(sd_within / sd_total, 3),
  criterio    = "< 0.50 → poca variación temporal; señal débil para identificar efectos",
  diagnostico = if_else(sd_within / sd_total < 0.50, "⚠ PROBLEMA", "OK")
)


# ── Tabla final ───────────────────────────────────────────────────────────────

tabla_df <- bind_rows(results) %>%
  select(test, variable, metrica, valor, criterio, diagnostico)

message("\n=== TABLA DE TESTS DIAGNÓSTICOS ===")
print(tabla_df, n = 30)

tabla_gt <- tabla_df %>%
  gt(groupname_col = "test") %>%
  tab_header(
    title    = "Tests diagnósticos: ¿pueden los datos trimestrales identificar amplificación algorítmica?",
    subtitle = "Cada test evalúa una condición necesaria para que el modelo tenga potencia de identificación"
  ) %>%
  cols_label(
    variable    = "Variable",
    metrica     = "Métrica",
    valor       = "Valor",
    criterio    = "Criterio de corte",
    diagnostico = "Diagnóstico"
  ) %>%
  tab_style(
    style = cell_fill(color = "#fde8e8"),
    locations = cells_body(rows = str_detect(diagnostico, "⚠"))
  ) %>%
  tab_style(
    style = cell_fill(color = "#e8f5e9"),
    locations = cells_body(rows = diagnostico == "OK")
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) %>%
  cols_width(
    variable    ~ px(140),
    metrica     ~ px(220),
    valor       ~ px(70),
    criterio    ~ px(300),
    diagnostico ~ px(120)
  ) %>%
  tab_source_note(
    "Verde = condición satisfecha. Rojo = problema de identificación.
     Criterios basados en la literatura de panel de datos (Mundlak 1978,
     Wooldridge 2010) y diseño de investigación en macroeconomía internacional."
  )

gtsave(tabla_gt,
       here("reports", "figures", "A_tabla_freq_tests.png"))

message("Tabla guardada: reports/figures/tabla_freq_tests.png")
message("\nA_testing_frequencies.R completado.")