library(readxl)
library(tidyverse)
library(lubridate)
library(here)

# Reemplazar paths:
usmpd <- read_excel(here("data", "external", "USMPD.xlsx"),
                    sheet = "Monetary Events") %>%
  mutate(
    date = case_when(
      is.numeric(Date) ~ as.Date(as.numeric(Date), origin = "1899-12-30"),
      TRUE             ~ as.Date(Date)
    )
  ) %>%
  select(date, date_time, SEP, PC, MP1, MP2, ED1, ED2, ED3, ED4)

panel <- read_csv(here("data", "processed", "panel_master_proxies.csv"), show_col_types = FALSE)
write_csv(panel, here("data", "processed", "panel_master_proxies.csv"))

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
panel <- read_csv(here("data", "processed", "panel_master_proxies.csv"),
                  show_col_types = FALSE) %>%
  left_join(usmpd_quarterly, by = c("year", "quarter")) %>%
  mutate(
    r_t_hf               = mp_hf_sum,
    inter_speed_hf       = r_t_hf * A_speed_lag1,
    inter_herding_hf     = r_t_hf * A_herding_lag1,
    inter_speed_net_hf   = r_t_hf * A_speed_net_lag1,    # nuevo
    inter_herding_net_hf = r_t_hf * A_herding_net_lag1   # nuevo
  )

message("Obs con r_t_hf:            ", sum(!is.na(panel$r_t_hf)))
message("r_t_hf media:              ", round(mean(panel$r_t_hf, na.rm = TRUE), 4))
message("r_t_hf sd:                 ", round(sd(panel$r_t_hf,   na.rm = TRUE), 4))
message("Trimestres sin evento FOMC:", sum(panel$r_t_hf == 0, na.rm = TRUE))

write_csv(panel, "data/processed/panel_master_proxies.csv")
message("Panel actualizado con sorpresas HF.")