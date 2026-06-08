# Pipeline Audit — AlgoAmp

**Fecha:** 2026-06-05  
**Auditor:** Claude econometrist-auditor (Opus 4.7)  
**Scripts auditados:** 22  
**Branch:** `feature/panel-extended-ae-quarterly-y`

---

## Resumen ejecutivo

| # | Script | Veredicto | Severidad máxima |
|---|--------|-----------|------------------|
| 1 | `00_master.R` | ERROR | CRÍTICO — orquestador desincronizado |
| 2 | `01_bis_download.R` | WARNING | MENOR |
| 3 | `01b_imf_equity.R` | PASS | MENOR |
| 4 | `01c_imf_macro_controls.R` | PASS | MENOR |
| 5 | `02_merge_toledo_bis.R` | WARNING | IMPORTANTE |
| 6 | `02b_merge_panel_extended.R` | ERROR | CRÍTICO — STOP JK confirmado |
| 7 | `03b_prep_external.R` | WARNING | IMPORTANTE |
| 8 | `03c_prep_jk_shocks.R` | WARNING | IMPORTANTE |
| 9 | `04_usmpd_merge.R` | ERROR | CRÍTICO — sobreescritura + signo invertido |
| 10 | `xml_processor.R` | PASS | — (no en pipeline) |
| 11 | `03_build_proxies.R` | WARNING | IMPORTANTE — AEs mezcladas |
| 12 | `04b_clustering_exploration.R` | WARNING | IMPORTANTE — features sin documentar |
| 13 | `04c_cluster_characterization.R` | PASS | MENOR |
| 14 | `A_testing_frequencies.R` | ERROR | CRÍTICO — Y incorrecta |
| 15 | `B_gmm_table.R` | ERROR | CRÍTICO — Y incorrecta, AEs no filtradas |
| 16 | `C_kiviet_lsdvc.R` | ERROR | CRÍTICO — Y incorrecta, AEs no filtradas |
| 17 | `05_panel_estimation.R` | ERROR | CRÍTICO — AEs no filtradas, footnote signo invertido |
| 18 | `06_panel_estimation_ext.R` | ERROR | CRÍTICO — Y obsoleta, no filtra EMEs |
| 19 | `07_estimation_jk.R` | ERROR | CRÍTICO — STOP JK + doble corrección signo + AEs |
| 20 | `08_triple_interaccion.R` | ERROR | CRÍTICO — AEs no filtradas |
| 21 | `09_local_projections.R` | ERROR | CRÍTICO — Y obsoleta + AEs no filtradas |
| 22 | `10_dynamic_panel.R` | ERROR | CRÍTICO — Y obsoleta + AEs no filtradas |

**Resultado global: NO CORRER `00_master.R`.** Doce de los 22 scripts tienen errores críticos. El estado actual del pipeline produce resultados con la variable dependiente errónea (la versión annual-repeated de Toledo en lugar de la trimestral del IMF BOP) en al menos seis scripts de estimación, AEs no filtradas en la muestra base, y el STOP de JK del Analysis Contract está confirmado y activo.

---

## Auditoría por script

### 1 · `R/00_master.R` — Orquestador

**Veredicto:** ERROR

**Hallazgos:**

- **CRÍTICO · Integración pipeline** El master no llama a `01b_imf_equity.R`, `01c_imf_macro_controls.R` ni `02b_merge_panel_extended.R`. Orden actual: `01 → 02 → 03c → 04 → 03 → 04b → 04c → 05 → 06 → 07`. Pero `03_build_proxies.R` y `05_panel_estimation.R` leen `panel_master_extended.csv` (output de `02b`), que no se construye en esta corrida.
- **CRÍTICO** El master tampoco incluye `08`, `09`, `10`, ni los scripts de robustez (`A`, `B`, `C`, `03b`).
- **IMPORTANTE · Orden** `03c_prep_jk_shocks.R` se corre antes de `03_build_proxies.R`, pero `03c` lee `panel_master_proxies.csv` (output de `03_build_proxies`). El input no existe en ese punto.

**Cómo debería ser:**
```r
run_script("R/data-ingestion/01_bis_download.R")
run_script("R/data-ingestion/01b_imf_equity.R")
run_script("R/data-ingestion/01c_imf_macro_controls.R")
run_script("R/data-ingestion/02_merge_toledo_bis.R")
run_script("R/data-ingestion/02b_merge_panel_extended.R")
run_script("R/data-ingestion/04_usmpd_merge.R")
run_script("R/proxy-engineering/03_build_proxies.R")
run_script("R/proxy-engineering/04b_clustering_exploration.R")
run_script("R/proxy-engineering/04c_cluster_characterization.R")
run_script("R/estimation/05_panel_estimation.R")
run_script("R/estimation/08_triple_interaccion.R")
# etc.
```

---

### 2 · `R/data-ingestion/01_bis_download.R` — Descarga BIS LBS

**Veredicto:** WARNING

- **✓ OK** `here::here()` en todas las rutas. Distingue assets/liabilities y total/banks/NBFI.
- **MENOR · Modo test** `TEST_MODE <- FALSE` está hardcoded. La asignación interna sobreescribe la del environment. Fix: `if (!exists("TEST_MODE")) TEST_MODE <- FALSE`.
- **MENOR** En línea 327 el `left_join` de `group` — verificar que asigna correctamente para PHL/EGY/PAK/UKR/MAR y las AEs nuevas.

---

### 3 · `R/data-ingestion/01b_imf_equity.R` — IMF BOP equity trimestral

**Veredicto:** PASS

- **✓ OK** Documenta explícitamente la elección P_F5 vs P_F51, el trade-off de cobertura histórica, y los países excluidos (KEN, SGP).
- **✓ OK** `portfolio_equity_usd_q` con nombre distinto evita colisiones en el merge.
- **MENOR · Validación de signo** No hay check empírico BRA 2020Q1 (outflow masivo COVID — debería ser negativo).
- **MENOR** `has_history` no se propaga al data appendix.

---

### 4 · `R/data-ingestion/01c_imf_macro_controls.R` — IMF WEO controles

**Veredicto:** PASS

- **✓ OK** La expansión anual→trimestral por repetición está documentada y es metodológicamente correcta para variables de estado (ratios).
- **MENOR** `debt_gdp` es variable nueva. Documentar en el data appendix.

---

### 5 · `R/data-ingestion/02_merge_toledo_bis.R` — Merge Toledo × BIS

**Veredicto:** WARNING

- **✓ OK** Filtra a `position == "assets", sector == "total"` antes del join. El `stopifnot()` línea 59 es la guardia correcta.
- **IMPORTANTE** Descarta liabilities y sectores para el merge principal. Las proxies netas en `03_build_proxies.R` dependen de `lbs_net_flows.csv` directamente, no del panel master. Documentar este flujo dual.
- **MENOR** Header dice "Input: data/interim/bis_panel_clean.csv" pero lee `lbs_panel_clean.csv`.

---

### 6 · `R/data-ingestion/02b_merge_panel_extended.R` — Panel extendido 30 países

**Veredicto:** ERROR

- **CRÍTICO · STOP del Analysis Contract confirmado** El Contract marca STOP: "`jk_CBI_median` NO está integrada en `02b_merge_panel_extended.R`". El script efectivamente NO joinea `shocks_fed_jk_t.csv`. Toda la robustez con JK queda invalidada.
- **CRÍTICO** `mp_shock` no se rehidrata para AEs. El bloque AE lista `mp_shock` y `vix` entre las columnas que quedarán NA. Pero `04_usmpd_merge` agrega `r_t_hf` y `mp_hf_sum`, **no `mp_shock`**. Cualquier modelo que use `mp_shock` trabaja con AEs en NA y EMEs con datos.
- **IMPORTANTE** KEN excluido pero N=20 sigue figurando en docs. El filtro a `EME_MODEL` reduce a N=19 EMEs.

**Cómo debería ser:** Agregar al final de `02b`:
```r
jk_q <- read_csv(here("data/raw/shocks_fed_jk_t.csv"), show_col_types = FALSE) |>
  mutate(date = as.Date(str_extract(start, "^[0-9-]+")),
         year = year(date), quarter = quarter(date)) |>
  group_by(year, quarter) |>
  summarise(across(c(MP_pm, CBI_pm, MP_median, CBI_median, pc1),
                   ~ sum(.x, na.rm = TRUE), .names = "jk_{.col}"),
            .groups = "drop")

panel_extended <- panel_extended |>
  left_join(jk_q, by = c("year", "quarter"))
```
Luego eliminar `03c_prep_jk_shocks.R` del pipeline.

---

### 7 · `R/data-ingestion/03b_prep_external.R` — work760 + EMP

**Veredicto:** WARNING

- **IMPORTANTE** No corre en el master. Construye `panel_master_proxies_ext.csv` que `06_panel_estimation_ext.R` necesita.
- **IMPORTANTE** Lee `panel_master_proxies.csv` con Y obsoleta.
- **MENOR** `iso2_map` incompleto — cubre 17 EMEs; faltan BGR/ROU/CRI/HRV/PHL/EGY/PAK/UKR/MAR. El `recode` devuelve NA y el filtro los descarta silenciosamente.

---

### 8 · `R/data-ingestion/03c_prep_jk_shocks.R` — Integrar shocks JK

**Veredicto:** WARNING

- **IMPORTANTE · Pipeline paralelo redundante** Lee `panel_master_proxies.csv` y escribe `panel_master_proxies_jk.csv`. La decisión del Contract era integrar JK en `02b`. Mientras el script siga existiendo se mantiene la duplicación con la Y obsoleta.
- **IMPORTANTE** `sum(MP_pm, na.rm = TRUE)` agrega todas las sorpresas FOMC del trimestre. Si se quiere efecto marginal por evento, conviene la media. Documentar.
- **MENOR** Sin chequeo de signo en 2020Q1.

---

### 9 · `R/data-ingestion/04_usmpd_merge.R` — Merge USMPD

**Veredicto:** ERROR

- **CRÍTICO · Sobreescritura destructiva del input** Línea 18: `write_csv(panel, here("data", "processed", "panel_master_proxies.csv"))` justo después de leer el mismo archivo. Si el script se interrumpe entre las líneas 18 y 57, el archivo queda sin `r_t_hf`. Eliminar.
- **CRÍTICO · Interacciones HF con signo equivocado** Líneas 44–50:
  ```r
  r_t_hf         = mp_hf_sum,
  inter_speed_hf = r_t_hf * A_speed_lag1,
  ```
  `r_t_hf` queda con la convención USMPD original (positivo = contractivo), pero los scripts de estimación luego hacen `r_t = -r_t_hf`. **Las interacciones `inter_*_hf` quedan con la convención contraria.** Anti-pattern exacto que prohíben las reglas del proyecto.

**Cómo debería ser:** Eliminar líneas 18 y 46–50. Dejar solo el merge de `r_t_hf`. Las interacciones se construyen una sola vez en cada script de estimación, después de corregir el signo.

---

### 10 · `R/data-ingestion/xml_processor.R` — Parseo XML Form ADV

**Veredicto:** PASS (no está en el pipeline principal)

- Script exploratorio. No lo llama el master, no produce inputs para estimación. `here::here()` correcto, sin issues funcionales.

---

### 11 · `R/proxy-engineering/03_build_proxies.R` — A_speed, A_herding

**Veredicto:** WARNING

- **✓ OK** A_speed como z-score país-específico, A_herding como correlación rolling 8Q. Rezagos `A_speed_lag1`, `A_herding_lag1` con `group_by(iso3c) + lag()` correctos.
- **IMPORTANTE · Mezcla AEs y EMEs** Lee `panel_master_extended.csv` con 30 países. Las proxies se calculan sobre los 30. Para A_herding: si USA domina la varianza del benchmark `bis_global_delta`, la "sincronía de las EMEs con el global" es en realidad sincronía con USA. Considerar dos benchmarks (EME-only vs full).
- **IMPORTANTE** Si `sd_abs_delta == 0`, la división da NaN. Sin manejo.

---

### 12 · `R/proxy-engineering/04b_clustering_exploration.R` — K-means

**Veredicto:** WARNING

- **IMPORTANTE** Línea 64 escala 5 features, pero el subtitle del biplot dice 4. Inconsistencia engañosa.
- **IMPORTANTE** Línea 109: `message("\n=== Asignación de clusters (k=3) ===")` con `kmeans(..., centers = 4, ...)`. Copy-paste de versión anterior.
- **IMPORTANTE** Clustering sobre 30 países (EMEs + AEs). La caracterización en `05` y `07` interpreta los clusters como "tipos algorítmicos" — si AEs y EMEs caen en el mismo cluster, la interpretación se ensucia.
- **MENOR** `cluster_colors` — el cluster 4 (`#9dac26`) casi indistinguible del cluster 3 (`#4dac26`).

---

### 13 · `R/proxy-engineering/04c_cluster_characterization.R` — Composición sectorial

**Veredicto:** PASS

- **✓ OK** `here::here()`, no estima nada, solo descriptivo.
- **MENOR** Subtitle dice "2013–2024" pero el código no filtra la ventana explícitamente.

---

### 14 · `R/proxy-engineering/A_testing_frequencies.R` — Tests diagnósticos

**Veredicto:** ERROR

- **CRÍTICO · Variable dependiente errónea** Línea 27: `Y = portfolio_equity_usd / 1e9`. El panel extendido tiene la versión correcta como `portfolio_equity_usd_q`. **La autocorrelación de 0.803 es artefacto puro de la repetición anual: cuatro trimestres consecutivos tienen el mismo valor de Y, por construcción.** El diagnóstico que motiva `10_dynamic_panel.R` está basado en este artefacto.
- **CRÍTICO** Mezcla AEs y EMEs.

---

### 15 · `R/proxy-engineering/B_gmm_table.R` — Tabla FE vs Arellano-Bond GMM

**Veredicto:** ERROR

- **CRÍTICO** Y errónea: línea 32: `portfolio_equity_usd / 1e9`.
- **CRÍTICO** AEs no filtradas.
- **IMPORTANTE** Coeficientes FE hardcodeados (0.852, -3.681, etc.) extraídos de `10_dynamic_panel.R`. Como `10` también tiene la Y vieja y AEs mezcladas, los números son inválidos. Y si los datos cambian, la tabla queda desactualizada silenciosamente. Contradice la filosofía RAP.
- **IMPORTANTE** Tabla duplicada: `tabla_df` y `tabla_final` casi idénticas. Solo la primera se guarda con `gtsave`.

---

### 16 · `R/proxy-engineering/C_kiviet_lsdvc.R` — Corrección Nickell-Kiviet

**Veredicto:** ERROR

- **CRÍTICO** Y errónea: línea 43.
- **CRÍTICO** AEs no filtradas.
- **IMPORTANTE** Hardcoded FE coefs. Si los números de referencia vienen de una corrida con Y vieja, la "verificación de igualdad algebraica" es ilusoria.
- **✓ OK** El razonamiento sobre `Δ = -(1+ρ)/(T-1)` y la cuantificación del sesgo Nickell (~1.9% con T=100) es técnicamente correcto.

---

### 17 · `R/estimation/05_panel_estimation.R` — Modelo principal

**Veredicto:** ERROR

- **✓ OK** Convención de signos documentada (líneas 39–43): `r_t_hf` original → `r_t = -r_t_hf`. Validación 2020Q1 explícita.
- **✓ OK** Interacciones construidas DESPUÉS de corregir el signo (líneas 44–48).
- **✓ OK** `cluster = ~iso3c` en todos los modelos. `feols()` en todos. Proxies con `_lag1`.
- **✓ OK** Y trimestral correcta: línea 38 usa `portfolio_equity_usd_q / 1e9`.
- **CRÍTICO · AEs no filtradas** Los modelos M1–M9 corren sobre el panel completo (19 EMEs + 11 AEs). El Contract §1.2 exige EMEs únicamente. R² cae de 0.25 (EME-only) a 0.06 (full) porque las AEs dominan la varianza.
- **CRÍTICO · Footnote con convención de signo invertida** Sección 6b líneas 308–336 — la `tabla_regimenes` lleva la nota: `"Positivo = contractivo en r_t."` Pero el script define `r_t = -r_t_hf` → positivo = expansivo. **La nota contradice la convención efectiva del modelo.** Un lector tomará el coeficiente -2.903 para crisis × A_speed e interpretará el signo al revés.
- **IMPORTANTE** `m_old` con `mp_shock` — por el bug en `02b`, `mp_shock` está NA en AEs. Corre solo sobre EMEs pero por accidente, no por diseño.
- **MENOR** Caption del mfx: "TWFE país + período" pero los modelos M2/M3 solo tienen `| iso3c`.

**Cómo debería ser:** Agregar `filter(country_group == "EME")`. Corregir el footnote a "Positivo = expansivo en r_t".

---

### 18 · `R/estimation/06_panel_estimation_ext.R` — Robustez Y alternativas

**Veredicto:** ERROR

- **CRÍTICO** Y obsoleta: línea 28: `portfolio_equity_usd / 1e9`. El "benchmark" para comparar con work760 usa la Y annual-repeated. La comparación con `Y_bank` y `Y_total` (trimestrales reales) es inválida.
- **CRÍTICO** AEs no filtradas.
- **IMPORTANTE** `panel_master_proxies_ext.csv` no está en master. Reproducibilidad rota.

---

### 19 · `R/estimation/07_estimation_jk.R` — Robustez shocks JK

**Veredicto:** ERROR

- **CRÍTICO · STOP JK del Contract activo** Lee `panel_master_proxies_jk.csv` construido vía `03c` sobre el panel viejo con Y annual-repeated.
- **CRÍTICO · Doble corrección de signo JK** Líneas 14–18:
  ```r
  jk_MP_pm  = -jk_MP_pm,
  jk_CBI_pm = -jk_CBI_pm,
  ```
  USMPD y JK tienen convenciones de origen opuestas, pero el script las niega a ambas. La tabla comparativa de robustez junta coeficientes con convenciones opuestas bajo el mismo nombre "Shock MP". El +9.671 de CBI × A_speed del README puede significar exactamente lo contrario de lo que se lee.
- **CRÍTICO** AEs no filtradas.
- **CRÍTICO** Y sin `_q`: línea 52 usa `portfolio_equity_usd / 1e9`.
- **IMPORTANTE** `p_shocks_temporales` mal construido — `select(r_t_hf)` elimina todas las columnas JK antes del pivot_longer. El gráfico solo muestra `r_t_hf`.
- **IMPORTANTE** Eje X `year` para datos trimestrales (línea 177). Regla del proyecto: usar variable fecha.
- **MENOR** Caption "Fuente: BIS CBS" — el proyecto migró a LBS.

---

### 20 · `R/estimation/08_triple_interaccion.R` — Triple interacción

**Veredicto:** ERROR

- **✓ OK** Signos: línea 45: `r_t = -r_t_hf`. Interacciones después (líneas 54–70).
- **✓ OK** `feols()`, `cluster = ~iso3c`, proxies con `_lag1`.
- **✓ OK** Y trimestral correcta: línea 41: `portfolio_equity_usd_q / 1e9`. Único script de extensión que usa la Y correcta.
- **CRÍTICO · AEs no filtradas** El panel tiene 30 países; falta `filter(country_group == "EME")`. Invalida la interpretación EME-específica del γ.
- **IMPORTANTE** Crisis dummy a nivel año — `crisis_d = as.integer(year %in% c(2008, 2009, 2020, 2021))`. El Contract §5.1 pide pre-comprometer con criterio objetivo (NBER, VIX threshold, Laeven-Valencia).

**Cómo debería ser:** Añadir `filter(country_group == "EME")`. Este es el script más cercano a estar listo.

---

### 21 · `R/estimation/09_local_projections.R` — Local projections

**Veredicto:** ERROR

- **✓ OK** Signos: línea 39: `r_t = -r_t_hf`. Inter_speed después.
- **✓ OK** `arrange(iso3c, year, quarter)` antes de leads (línea 49).
- **CRÍTICO · Y obsoleta** Línea 38: `portfolio_equity_usd / 1e9`. La Y annual-repeated **destruye toda la lógica de horizontes**: si Y es constante dentro del año, `lead(Y, 1)` da el mismo valor que Y_h0 en la mayoría de casos.
- **CRÍTICO** AEs no filtradas.
- **IMPORTANTE** No chequea gaps en el panel. Si un país tiene un trimestre faltante, `lead()` toma el siguiente disponible. Sugerencia: `complete()` por (iso3c, year, quarter) antes de leads.

---

### 22 · `R/estimation/10_dynamic_panel.R` — Panel dinámico con Y_lag

**Veredicto:** ERROR

- **CRÍTICO · Y obsoleta** Línea 46: `portfolio_equity_usd / 1e9`. **La justificación entera del script** (autocorrelación = 0.803 → necesidad de Y_lag) **es artefacto de la Y annual-repeated.** Con Y trimestral real, la autocorrelación cae sustancialmente.
- **CRÍTICO** AEs no filtradas.
- **IMPORTANTE** `lag()` sin pdata.frame — con `group_by(iso3c) + lag(Y, 1)`, si hay trimestres faltantes, `lag()` toma el valor anterior disponible, no el trimestre inmediatamente anterior.

---

## Issues críticos del pipeline

1. **STOP del Analysis Contract activo.** `02b_merge_panel_extended.R` no integra los shocks JK. Todos los resultados de `07_estimation_jk.R` provienen del panel viejo de Toledo (Y annual-repeated). El Contract dice "No proceder a estimación hasta resolver este gap".

2. **Variable dependiente errónea en seis scripts de estimación.** `05` y `08` usan `portfolio_equity_usd_q` (correcto). `06`, `07`, `09`, `10`, `A`, `B`, `C` usan `portfolio_equity_usd` (annual-repeated). Consecuencia más insidiosa: la autocorrelación 0.803 que motiva agregar Y_lag en `10` y la corrección Kiviet en `C` son artefactos de la repetición anual.

3. **AEs en muestra base en TODOS los scripts de estimación.** Ninguno filtra `country_group == "EME"`. Los modelos pooleados violan el STOP del Contract §1.2. El R² cae de 0.25 (EME-only) a 0.06 (full sample) porque las AEs dominan la varianza.

4. **Doble corrección de signo en `07_estimation_jk.R`.** USMPD y JK tienen convenciones de origen opuestas, pero el script niega a ambas. La tabla comparativa junta coeficientes con convenciones opuestas bajo el mismo nombre "Shock MP".

5. **Orquestador desincronizado.** `00_master.R` no llama a `01b`, `01c`, `02b`, `08`, `09`, `10`, ni a robustez. Llama a `03c` antes que `03_build_proxies` (el primero necesita el segundo). Reproducibilidad completa imposible.

6. **Sobreescritura destructiva e interacciones con signo equivocado en `04_usmpd_merge.R`.** Línea 18 sobreescribe el input antes de modificarlo. Líneas 46–50 construyen `inter_*_hf` con la convención de signo opuesta a la que usa la estimación.

7. **Hardcoded coefficients en `B_gmm_table.R` y `C_kiviet_lsdvc.R`.** Valores FE de referencia (0.852, -3.681, etc.) hardcodeados desde `10_dynamic_panel.R`, que a su vez corre con Y obsoleta y AEs mezcladas. Las comparaciones de robustez están contra un benchmark inválido.

---

## Gaps de integración

| Output esperado | Producido por | Consumido por | Estado |
|---|---|---|---|
| `panel_master_extended.csv` | `02b_merge_panel_extended.R` | `03_build_proxies.R`, `05`, `08` | **02b no se llama en `00_master.R`** |
| Shocks JK en panel extendido | `02b` (debería) | `07_estimation_jk.R` | **NO INTEGRADO — STOP activo** |
| `panel_master_proxies_jk.csv` | `03c_prep_jk_shocks.R` (pipeline paralelo) | `07_estimation_jk.R` | Existe pero con Y obsoleta |
| `panel_master_proxies_ext.csv` | `03b_prep_external.R` | `06_panel_estimation_ext.R` | `03b` no está en master |
| `cluster_assignments.csv` | `04b_clustering_exploration.R` | `05`, `07_estimation_jk.R` | OK pero clustering sobre 30 países mixtos |
| `r_t_hf` en AEs | `04_usmpd_merge.R` | Todos los scripts de estimación | Propagación por join (year, quarter) ✓ |
| `mp_shock` en AEs | ? | `05_panel_estimation.R` (`m_old`) | Queda NA en AEs |

---

## Recomendaciones prioritarias

### 1. Resolver el STOP de JK (prioridad inmediata)
Integrar `shocks_fed_jk_t.csv` directamente en `02b_merge_panel_extended.R`. Eliminar `03c_prep_jk_shocks.R` del pipeline o reescribirlo para que lea `panel_master_extended.csv`. Esto desbloquea la Condición 2 del Contract.

### 2. Filtrar AEs en TODOS los scripts de estimación
Agregar `filter(country_group == "EME")` (o `iso3c %in% EME_MODEL`) en cada uno de `05`, `06`, `07`, `08`, `09`, `10`, `A`, `B`, `C` después del primer `mutate`. Si la intención es correr AEs como falsificación (Contract §6.1), hacerlo en scripts separados con sufijo `_ae`.

### 3. Reemplazar `portfolio_equity_usd` por `portfolio_equity_usd_q` en seis scripts
Afecta: `06`, `07`, `09`, `10`, `A`, `B`, `C`. Después rever: si la autocorrelación de Y con la versión trimestral cae por debajo de 0.5–0.6, `10_dynamic_panel.R` y `C_kiviet_lsdvc.R` pierden su justificación. Las LP en `09` recién entonces son informativas.

### 4. Reescribir `00_master.R` con el orden correcto
Incluir `01b`, `01c`, `02b`, `08`, `09`, `10`. Decidir si los scripts de robustez (`A`, `B`, `C`, `03b`) van en el master principal o en uno separado (`00_robustness.R`).

### 5. Corregir doble convención de signo en `07_estimation_jk.R`
Verificar empíricamente la convención del CSV `shocks_fed_jk_t.csv` antes de aplicar la negación. Test mínimo: el shock JK MP de 2008Q4 debe ser fuertemente expansivo. Asegurar que `r_t` (USMPD) y `jk_*` tienen la **misma convención efectiva** después de las transformaciones.

### 6. Eliminar sobreescritura e `inter_*_hf` de `04_usmpd_merge.R`
Quitar líneas 18 y 46–50. Dejar el script solo para joinear `r_t_hf`. Las interacciones se construyen una sola vez en cada script de estimación.

### 7. Reportar sensibilidad a Y en data appendix
Cuando el pipeline corra corregido, comparar los coeficientes principales (β₁, β₅, γ) con Y anual-repeated vs Y trimestral. El Contract Condición 3 §2d (sensibilidad de agregación) compromete reportar este análisis.

---

**Veredicto global del pipeline: REPLANTEAR ESPECIFICACIÓN ANTES DE CORRER.**

No correr `R/00_master.R` en su estado actual. Las correcciones 1–3 son obligatorias antes de cualquier tabla que vaya al paper. Las correcciones 4–7 son higiene de reproducibilidad. Una vez resueltas, re-auditar `05`, `07` y `08` específicamente.
