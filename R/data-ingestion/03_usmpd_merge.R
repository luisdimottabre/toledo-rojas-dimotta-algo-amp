library(readxl)
library(tidyverse)

# ── Leer hoja Monetary Events ─────────────────────────────────
usmpd <- read_excel(
  "data/external/USMPD.xlsx",
  sheet = "Monetary Events"
) %>%
  mutate(date = as.Date(Date)) %>%
  select(date, date_time, SEP, PC, MP1, MP2, ED1, ED2, ED3, ED4)

glimpse(usmpd)
# ── Agregar a trimestral ──────────────────────────────────────
usmpd_quarterly <- usmpd %>%
  mutate(
    year    = lubridate::year(date),
    quarter = lubridate::quarter(date)
  ) %>%
  group_by(year, quarter) %>%
  summarise(
    mp_hf_sum  = sum(MP1,  na.rm = TRUE),  # principal
    mp_hf_mean = mean(MP1, na.rm = TRUE),  # robustez
    n_eventos  = n(),
    .groups    = "drop"
  )

# Diagnóstico rápido
message("Trimestres con datos: ", nrow(usmpd_quarterly))
message("Rango: ", min(usmpd_quarterly$year), " — ", max(usmpd_quarterly$year))
print(usmpd_quarterly %>% filter(year >= 2000) %>% head(12))

# ── Mergear con panel_master_proxies ──────────────────────────
panel <- read_csv("data/processed/panel_master_proxies.csv",
                  show_col_types = FALSE) %>%
  left_join(usmpd_quarterly, by = c("year", "quarter")) %>%
  mutate(
    # Reemplazar mp_shock viejo por la sorpresa de alta frecuencia
    r_t_hf    = mp_hf_sum,
    inter_speed_hf   = r_t_hf * A_speed_lag1,
    inter_herding_hf = r_t_hf * A_herding_lag1
  )

message("Obs con r_t_hf: ", sum(!is.na(panel$r_t_hf)))

write_csv(panel, "data/processed/panel_master_proxies.csv")
message("Panel actualizado con sorpresas HF.")