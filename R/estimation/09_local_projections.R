# =============================================================================
# 09_local_projections.R
# Proyecciones locales (Jordà 2005) para h = 0, 1, 2, 3, 4 trimestres
#
# Modelo para cada horizonte h:
#   Y_{i,t+h} = αʰ·r_t + βʰ·A_{i,t-1} + γʰ·(r_t × A_{i,t-1}) + μ_i + ε_{it}
#
# γʰ es el coeficiente de interés: amplificación algorítmica en el horizonte h.
# Su perfil temporal distingue entre dos mecanismos:
#   - γʰ significativo solo en h=0      → canal de velocidad / HFT
#   - γʰ significativo y persistente    → canal de herding estructural
#
# Se estima para: A_speed (proxy principal identificada en 06)
# Se desagrega por régimen (crisis vs. normal) para ver si la amplificación
# persiste o se revierte post-crisis.
#
# Input:  data/processed/panel_master_proxies.csv
# Output: reports/figures/lp_gamma_profile.png
#         reports/figures/lp_gamma_regimen.png
#         reports/figures/lp_all_coefs.png
# =============================================================================

library(tidyverse)
library(fixest)
library(here)

DATA_PROC   <- here("data", "processed")
FIGURES_DIR <- here("reports", "figures")

HORIZONTES <- 0:4   # h en trimestres


# ── 1. Cargar y preparar ──────────────────────────────────────────────────────

panel_base <- read_csv(file.path(DATA_PROC, "panel_master_proxies.csv"),
                       show_col_types = FALSE) %>%
  mutate(
    Y        = portfolio_equity_usd_q / 1e9,
    r_t      = -r_t_hf,
    crisis_d = as.integer(vix > 30),
    inter_speed = r_t * A_speed_lag1
  ) %>%
  filter(!is.na(Y), !is.na(r_t), country_group == "EME")

# Construir leads de Y dentro de cada país
# CRÍTICO: ordenar por (iso3c, year, quarter) antes de usar lead()
# Los leads cruzan años dentro del mismo país — verificar que no haya gaps
panel_lp <- panel_base %>%
  arrange(iso3c, year, quarter) %>%
  group_by(iso3c) %>%
  mutate(
    Y_h0 = Y,
    Y_h1 = lead(Y, 1),
    Y_h2 = lead(Y, 2),
    Y_h3 = lead(Y, 3),
    Y_h4 = lead(Y, 4)
  ) %>%
  ungroup()

# Diagnóstico: cuántas obs quedan por horizonte
message("Obs disponibles por horizonte (no-NA en Y_hX y A_speed_lag1):")
for (h in HORIZONTES) {
  col <- paste0("Y_h", h)
  n   <- sum(!is.na(panel_lp[[col]]) & !is.na(panel_lp$A_speed_lag1))
  message(sprintf("  h = %d : %d obs", h, n))
}


# ── 2. Estimación por horizonte ───────────────────────────────────────────────
# Para cada h estimamos tres versiones:
#   (a) Full sample
#   (b) Solo períodos de crisis
#   (c) Solo períodos normales

run_lp <- function(data, h, subset = "full") {
  y_col <- paste0("Y_h", h)
  
  df <- data %>%
    filter(!is.na(.data[[y_col]]), !is.na(A_speed_lag1))
  
  if (subset == "crisis") df <- filter(df, crisis_d == 1)
  if (subset == "normal") df <- filter(df, crisis_d == 0)
  
  if (nrow(df) < 30) {
    warning(sprintf("h=%d, subset=%s: solo %d obs — modelo no estimado.", h, subset, nrow(df)))
    return(NULL)
  }
  
  # Renombrar la variable dependiente para que feols la tome
  df <- df %>% rename(Y_dep = all_of(y_col))
  
  feols(
    Y_dep ~ r_t + A_speed_lag1 + inter_speed | iso3c,
    data    = df,
    cluster = ~iso3c
  )
}

# Correr los modelos y guardar en listas
models_full   <- map(HORIZONTES, ~ run_lp(panel_lp, .x, "full"))
models_crisis <- map(HORIZONTES, ~ run_lp(panel_lp, .x, "crisis"))
models_normal <- map(HORIZONTES, ~ run_lp(panel_lp, .x, "normal"))

names(models_full)   <- paste0("h", HORIZONTES)
names(models_crisis) <- paste0("h", HORIZONTES)
names(models_normal) <- paste0("h", HORIZONTES)


# ── 3. Extraer γʰ y sus intervalos de confianza ──────────────────────────────

extract_gamma <- function(models, subset_label) {
  map_dfr(names(models), function(h_name) {
    m <- models[[h_name]]
    if (is.null(m)) return(NULL)
    
    h_num <- as.integer(str_remove(h_name, "h"))
    cfs   <- coef(m)
    ses   <- sqrt(diag(vcov(m)))
    
    if (!"inter_speed" %in% names(cfs)) return(NULL)
    
    tibble(
      h       = h_num,
      subset  = subset_label,
      gamma   = cfs["inter_speed"],
      se      = ses["inter_speed"],
      ci90_lo = gamma - 1.645 * se,
      ci90_hi = gamma + 1.645 * se,
      ci95_lo = gamma - 1.960 * se,
      ci95_hi = gamma + 1.960 * se,
      pval    = 2 * pnorm(-abs(gamma / se)),
      n_obs   = nobs(m)
    )
  })
}

gamma_full   <- extract_gamma(models_full,   "Full sample")
gamma_crisis <- extract_gamma(models_crisis, "Crisis")
gamma_normal <- extract_gamma(models_normal, "Normal")

gamma_all <- bind_rows(gamma_full, gamma_crisis, gamma_normal) %>%
  mutate(subset = factor(subset,
                         levels = c("Full sample", "Normal", "Crisis")))

message("\n=== PERFIL DE γʰ POR HORIZONTE ===")
print(
  gamma_all %>%
    select(subset, h, gamma, se, pval, n_obs) %>%
    mutate(across(c(gamma, se, pval), ~ round(.x, 3))),
  n = 30
)


# ── 4. Gráfico 1: perfil de γʰ — full sample ─────────────────────────────────

p_gamma_full <- ggplot(gamma_full, aes(x = h, y = gamma)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = ci95_lo, ymax = ci95_hi),
              fill = "#2166ac", alpha = 0.10) +
  geom_ribbon(aes(ymin = ci90_lo, ymax = ci90_hi),
              fill = "#2166ac", alpha = 0.18) +
  geom_line(color = "#2166ac", linewidth = 1.1) +
  geom_point(color = "#2166ac", size = 3) +
  geom_point(
    data = filter(gamma_full, pval < 0.10),
    color = "#2166ac", size = 3, shape = 19
  ) +
  geom_point(
    data = filter(gamma_full, pval >= 0.10),
    color = "#2166ac", size = 3, shape = 1       # círculo vacío = no sign.
  ) +
  scale_x_continuous(breaks = HORIZONTES,
                     labels = paste0("h=", HORIZONTES)) +
  labs(
    title    = "Perfil temporal del coeficiente de amplificación algorítmica",
    subtitle = "γʰ = coef. de r_t × A_speed(t-1) en Y_{i,t+h}  |  Full sample  |  IC 90% y 95%",
    x        = "Horizonte (trimestres)",
    y        = "γʰ  (efecto marginal de A_speed sobre transmisión del shock)",
    caption  = "Círculo lleno = p < 0.10. SE clusterizados a nivel país. FE de país."
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURES_DIR, "09_lp_gamma_profile.png"),
       p_gamma_full, width = 8, height = 5, dpi = 150)
message("Guardado: lp_gamma_profile.png")


# ── 5. Gráfico 2: γʰ por régimen (crisis vs. normal) ─────────────────────────

colores <- c("Full sample" = "#555555",
             "Normal"      = "#2166ac",
             "Crisis"      = "#d6604d")

p_gamma_regimen <- ggplot(gamma_all,
                          aes(x = h, y = gamma,
                              color = subset, fill = subset)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = ci90_lo, ymax = ci90_hi),
              alpha = 0.10, color = NA) +
  geom_line(linewidth = 1.0) +
  geom_point(size = 2.8) +
  scale_color_manual(values = colores) +
  scale_fill_manual(values  = colores) +
  scale_x_continuous(breaks = HORIZONTES,
                     labels = paste0("h=", HORIZONTES)) +
  facet_wrap(~ subset, ncol = 3) +
  labs(
    title    = "Dinámica temporal de la amplificación algorítmica por régimen",
    subtitle = "γʰ = coef. de r_t × A_speed(t-1) en Y_{i,t+h}  |  IC 90%  |  FE país",
    x        = "Horizonte (trimestres)",
    y        = "γʰ",
    caption  = "SE clusterizados a nivel país. Crisis = VIX>30 (estrés financiero global)."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title      = element_text(face = "bold"),
    legend.position = "none"
  )

ggsave(file.path(FIGURES_DIR, "09_lp_gamma_regimen.png"),
       p_gamma_regimen, width = 11, height = 4.5, dpi = 150)
message("Guardado: lp_gamma_regimen.png")


# ── 6. Gráfico 3: los tres coeficientes (αʰ, βʰ, γʰ) — full sample ───────────
# Útil para ver si el efecto directo del shock también tiene dinámica propia

extract_all_coefs <- function(models, subset_label) {
  map_dfr(names(models), function(h_name) {
    m <- models[[h_name]]
    if (is.null(m)) return(NULL)
    h_num <- as.integer(str_remove(h_name, "h"))
    cfs <- coef(m)
    ses <- sqrt(diag(vcov(m)))
    tibble(
      h        = h_num,
      subset   = subset_label,
      coef_name = names(cfs),
      estimate  = as.numeric(cfs),
      se        = as.numeric(ses)
    ) %>%
      mutate(
        ci90_lo = estimate - 1.645 * se,
        ci90_hi = estimate + 1.645 * se
      )
  })
}

all_coefs_full <- extract_all_coefs(models_full, "Full sample") %>%
  filter(coef_name %in% c("r_t", "A_speed_lag1", "inter_speed")) %>%
  mutate(coef_name = recode(coef_name,
                            "r_t"          = "αʰ — Shock directo (r_t)",
                            "A_speed_lag1" = "βʰ — Nivel A_speed",
                            "inter_speed"  = "γʰ — Amplificación (r_t × A_speed)"
  ))

p_all_coefs <- ggplot(all_coefs_full,
                      aes(x = h, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = ci90_lo, ymax = ci90_hi),
              fill = "#2166ac", alpha = 0.15) +
  geom_line(color = "#2166ac", linewidth = 1.0) +
  geom_point(color = "#2166ac", size = 2.5) +
  scale_x_continuous(breaks = HORIZONTES,
                     labels = paste0("h=", HORIZONTES)) +
  facet_wrap(~ coef_name, scales = "free_y", ncol = 3) +
  labs(
    title    = "Proyecciones locales: dinámica de todos los coeficientes",
    subtitle = "Full sample  |  IC 90%  |  FE país  |  SE clusterizados a nivel país",
    x        = "Horizonte (trimestres)",
    y        = "Coeficiente estimado"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURES_DIR, "09_lp_all_coefs.png"),
       p_all_coefs, width = 11, height = 4, dpi = 150)
message("Guardado: lp_all_coefs.png")


# ── 7. Tabla resumen de γʰ ────────────────────────────────────────────────────

message("\n=== TABLA RESUMEN: γʰ POR HORIZONTE Y RÉGIMEN ===")
gamma_wide <- gamma_all %>%
  mutate(
    resultado = sprintf("%.3f (%.3f) [p=%.2f] N=%d",
                        gamma, se, pval, n_obs)
  ) %>%
  select(subset, h, resultado) %>%
  pivot_wider(names_from = subset, values_from = resultado)

print(gamma_wide, n = 20)

message("\n09_local_projections.R completado.")