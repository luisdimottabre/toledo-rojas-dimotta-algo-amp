library(tidyverse)
library(readxl)
library(lubridate)
library(here)

panel_main <- read_csv(here("data/processed/panel_master_proxies.csv")) |>
  mutate(date = as.Date(date))

target_iso3 <- unique(panel_main$iso3c)

# ── 1. work760 ────────────────────────────────────────────────────────────────
cap_flows <- read_excel(here("data/raw/work760_dataset.xlsx"), sheet = "data") |>
  filter(countrycode %in% target_iso3) |>
  mutate(
    date = as.Date(paste0(year, "-", sprintf("%02d", (quarter - 1) * 3 + 1), "-01")),
    bank_inflows_760 = Bank_PD_inflows + Bank_OID_inflows,
    total_inflows_760 = rowSums(
      across(c(Bank_PD_inflows, Corp_PD_inflows, Gov_PD_inflows,
               Bank_OID_inflows, Corp_OID_inflows)),
      na.rm = TRUE
    )
  ) |>
  select(iso3c = countrycode, date, bank_inflows_760, total_inflows_760)

# ── 2. EMP (solo para análisis de régimen, muestra restringida) ───────────────
iso2_map <- c(ar="ARG",br="BRA",cl="CHL",cn="CHN",co="COL",cz="CZE",
              hu="HUN",id="IDN",`in`="IND",mx="MEX",my="MYS",
              pe="PER",pl="POL",ru="RUS",th="THA",tr="TUR",za="ZAF")

emp_quarterly <- read_csv(here("data/raw/EMP_allcountries_v_2.1.csv")) |>
  mutate(
    iso2  = str_extract(country, "^[a-z]+"),
    iso3c = recode(iso2, !!!iso2_map),
    date  = as.Date(date),
    year  = year(date),
    qtr   = quarter(date),
    date  = as.Date(paste0(year, "-", sprintf("%02d", (qtr - 1) * 3 + 1), "-01"))
  ) |>
  filter(iso3c %in% target_iso3) |>
  group_by(iso3c, date) |>
  summarise(
    emp_mean = mean(curr.emp, na.rm = TRUE),
    emp_max  = max(abs(curr.emp), na.rm = TRUE),
    .groups  = "drop"
  )

# ── 3. Merge ──────────────────────────────────────────────────────────────────
panel_extended <- panel_main |>
  left_join(cap_flows,    by = c("iso3c", "date")) |>
  left_join(emp_quarterly, by = c("iso3c", "date"))

write_csv(panel_extended, here("data/processed/panel_master_proxies_ext.csv"))
message("Cols nuevas: ", paste(setdiff(names(panel_extended), names(panel_main)), collapse = ", "))