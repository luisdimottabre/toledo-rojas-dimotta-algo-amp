# toledo-rojas-dimotta-algorithmic-amplification

<a target="_blank" href="https://cookiecutter-data-science.drivendata.org/">
    <img src="https://img.shields.io/badge/CCDS-Project%20template-328F97?logo=cookiecutter" />
</a>

**Algorithmic Intermediation and the International Transmission of U.S. Monetary Policy**

Investigación sobre cómo la homogeneidad de comportamiento entre fondos algorítmicos y cuantitativos amplifica o atenúa la transmisión de shocks de política monetaria de EE.UU. hacia economías de mercados emergentes (EMEs). Un modelo DSGE de dos regiones formaliza un único parámetro —homogeneidad algorítmica φ— que determina si la intermediación algorítmica amplifica o amortigua un shock, y predice que el efecto es *state-dependent*: atenúa en tiempos normales, amplifica en crisis. La parte empírica testea esa predicción en un panel de flujos de portafolio hacia 19 EMEs (2000–2024), con proxies de comportamiento algorítmico construidas sobre estadísticas bancarias del BIS.

**Autores:** Fernando Toledo · Luis Dimotta Bré · Gabriel Montes-Rojas
**Institución:** FCE-UBA / UNLP

---

## Modelo principal

Especificación base:

```
Y_it = α · r_t + β · A_{i,t-1} + γ · (r_t × A_{i,t-1}) + μ_i + ε_it
```

Resultado central — triple interacción saturada con régimen de crisis:

```
Y_it = β₁·r_t + β₂·A_{i,t-1} + β₃·Crisis_t
     + β₄·(r_t×A_{i,t-1}) + β₅·(A_{i,t-1}×Crisis_t) + β₆·(r_t×Crisis_t)
     + γ·(r_t×A_{i,t-1}×Crisis_t) + μ_i + ε_it
```

| Variable | Definición | Signo / convención |
|---|---|---|
| `Y_it` | Flujo de portafolio de equity del país *i* en el trimestre *t* (USD bn) | IMF Balance of Payments (BPM6) |
| `r_t` | Sorpresa de política monetaria HF de EE.UU. (`-r_t_hf`, USMPD/FRBSF) | **Positivo = expansivo**; validado contra 2020Q1 |
| `A_speed` | z-score país-específico de \|Δ% assets\|, rezagado 1 período | Velocidad de ajuste inusual — sin análogo teórico directo a φ |
| `A_herding` | Correlación rolling 8Q entre Δ% país y benchmark global, rezagada 1 período | **Análogo empírico de φ** (homogeneidad algorítmica): mide la correlación de comportamiento entre fondos, no su velocidad |
| `Crisis_t` | `I(VIX>30)` | Variable de estado del umbral de amplificación φ*; reemplaza al dummy de fechas fijas de versiones anteriores |
| `γ` (triple) | Coeficiente de interés | Negativo y significativo en crisis = amplificación algorítmica de la salida de capital, condicional al régimen |
| `μ_i` | Efectos fijos de país | SE clusterizados a nivel país (`~iso3c`) |

`A_speed` y `A_herding` tienen corr. = 0.074 — capturan mecanismos distintos. Estimador: `feols()` (fixest); pull factors en un único `feols`, nunca en dos etapas.

**Mapeo al modelo teórico.** El modelo teórico (ver `docs/AI and algorithmic intermediation/`) formaliza la homogeneidad algorítmica φ ∈ [0,1] — la fracción de varianza del error de pronóstico que comparten los fondos entre sí. Cuando φ es alta, los errores correlacionados sobreviven a la agregación y amplifican el shock; cuando es baja, los errores idiosincráticos se cancelan y el sector algorítmico estabiliza. El umbral φ* a partir del cual el sector amplifica en vez de atenuar cae cuando los fundamentales se deterioran (Proposición 3) — el mismo sector puede calmar los flujos en tiempos normales y amplificarlos en crisis sin que φ cambie. `A_herding` es la proxy empírica de φ; `Crisis_t = I(VIX>30)` es la proxy del umbral state-dependent (la Fig. 3 del modelo teórico usa VIX como variable de estado, igual que el pipeline empírico).

---

## Fuentes de datos

| Fuente | Descripción | Archivo |
|---|---|---|
| BIS LBS (`WS_LBS_D_PUB`) | Locational Banking Statistics — perspectiva contraparte. Assets/liabilities × total/bancos/NBFI | `data/interim/lbs_panel_clean.csv` |
| IMF BOP (BPM6) | Flujos de portafolio de equity trimestrales, 19 EME + 9 AE (falsificación) | `data/processed/imf_equity_quarterly.csv` |
| IMF WEO | Controles macro (crecimiento PBI, cuenta corriente/PBI, deuda/PBI) | `data/processed/imf_macro_controls_quarterly.csv` |
| USMPD / FRBSF | Sorpresas MP intradiarias (MP1, ED1-ED4). Acosta et al. (2025) | `data/external/USMPD.xlsx` |
| Jarociński-Karadi | Descomposición MP puro / CBI, por restricción de signo y por mediana | `data/raw/shocks_fed_jk_t.csv`, `shocks_fed_jk_m.csv` |
| CBOE VIX | Variable de estado del régimen de crisis (`Crisis_t = I(VIX>30)`) | incluido en `panel_master_proxies.csv` |
| Avdjiev et al. (2022, BIS WP 760) | Y alternativos: bank inflows / total inflows | `data/raw/work760_dataset.xlsx` |
| CFTC Traders in Financial Futures (TFF) | Posicionamiento de Leveraged Funds — evidencia de mecanismo independiente (anexo, no en pipeline principal) | `data/raw/tff-futures_only-dump.csv`, `data/external/cot_*.csv` |
| Panel Toledo | Panel macroeconómico base, 30 países (19 EME + 9 AE), 2000–2024 | `data/raw/panel_trimestral.csv` |

---

## Proxies algorítmicas

Construidas sobre BIS LBS assets totales (inflows) y flujos netos (assets − liabilities):

| Proxy | Construcción | Interpretación |
|---|---|---|
| `A_speed` | z-score país-específico de \|Δ% assets\| | Velocidad de ajuste inusual |
| `A_herding` | Correlación rolling 8Q entre Δ% país y benchmark global | Sincronía de comportamiento — análogo empírico de φ |
| `A_speed_net` | z-score de \|Δ% flujo neto\| | Velocidad en posición neta |
| `A_herding_net` | Correlación rolling 8Q entre flujo neto y benchmark neto | Sincronía en posición neta |
| `Crisis_t` | `I(VIX>30)` | Régimen de estrés financiero global — umbral φ* |

Correlación `A_speed`/`A_herding` = 0.074 — capturan mecanismos distintos sin redundancia.

**Nota sobre desglose sectorial:** la LBS separa bancos y NBFI (hedge funds, fondos de inversión, SPVs). Se usa `total` como proxy base por continuidad temporal (la actividad algorítmica pre-2008 vivía embebida en banca de inversión; el Volcker Rule forzó la migración a NBFI post-2013). NBFI se usa como validación en submuestra 2013–2024 (script `12`).

---

## Pipeline de análisis

El pipeline se ejecuta desde `R/00_master.R`. Requiere un `.Rproj` o `.here` en la raíz para que `here::here()` resuelva los paths correctamente.

```
R/
├── 00_master.R                          # Orquestador — corre el pipeline completo
│
├── data-ingestion/
│   ├── 01_bis_download.R                # Descarga BIS LBS vía SDMX REST API
│   ├── 01b_imf_equity.R                 # Y_it trimestral real vía IMF BOP (BPM6)
│   ├── 01c_imf_macro_controls.R         # gdp_growth, ca_gdp, debt_gdp vía IMF WEO
│   ├── 02_merge_toledo_bis.R            # Merge panel Toledo × BIS + flujos netos
│   ├── 02b_merge_panel_extended.R       # Agrega shocks Jarociński-Karadi
│   ├── 03b_prep_external.R              # Panel extendido (Y alternativos, work760)
│   ├── 04_usmpd_merge.R                 # Agrega sorpresas HF USMPD, construye r_t_hf
│   ├── xml_processor.R                  # Utilidades de parseo XML (SEC EDGAR, exploratorio)
│   │
│   │   # ── Anexo COT / leveraged funds — NO están en 00_master.R ──
│   ├── 5a_fomc_events.R                 # Event-study FOMC en futuros de moneda EM
│   └── 5b_ofr_currency_futures.R        # Posicionamiento COT en monedas EM + MSCI EM
│
├── proxy-engineering/
│   ├── 03_build_proxies.R               # Construye A_speed, A_herding y versiones netas
│   ├── 04b_clustering_exploration.R     # K-means k=4, elbow/silhouette, visualizaciones
│   ├── 04c_cluster_characterization.R   # Composición sectorial LBS por cluster + NBFI share
│   ├── A_testing_frequencies.R          # Tests de frecuencia/varianza within-country de proxies
│   ├── B_gmm_table.R                    # Comparación FE vs. GMM
│   ├── C_kiviet_lsdvc.R                 # Corrección Kiviet (LSDVC) — motivación a revisar
│   │
│   │   # ── Anexo de confounders — NO están en 00_master.R ──
│   ├── D_confounding_analysis.R         # GFC, carry trade, risk-off, fundamentals (D1/D2/D5)
│   └── E_triple_confounding.R           # Confounders sobre la triple interacción + Oster
│
└── estimation/
    ├── 05_panel_estimation.R            # Modelos M1–M9, efectos marginales, regímenes, placebo
    ├── 06_panel_estimation_ext.R        # Robustez con Y alternativos (bank/total inflows)
    ├── 07b_estimation_jk.R              # Robustez JK × A_speed
    ├── 07c_estimation_jk_herding.R      # Robustez JK × A_herding (triple con Crisis_t)
    ├── 08_triple_interaccion.R          # Resultado central: r_t × A_herding × Crisis_t
    ├── 09_local_projections.R           # Local projections (Jordà)
    ├── 10_dynamic_panel.R               # Panel dinámico — test de estabilidad de γ_speed
    ├── 11_eme_vs_ae_comparison.R        # Falsificación EME vs. AE (pre-comprometida)
    ├── 12_nbfi_estimation.R             # Submuestra NBFI post-2013 (EME/AE/combinado)
    │
    │   # ── Extensiones de 08 para las tablas del paper — NO están en 00_master.R ──
    ├── 17_triple_herding_push_factors.R  # Triple + push factors (VIX/GDP/CA) en un único feols
    ├── 18_robustness_battery_herding.R   # Batería de 12 checks de robustez de γ (tabla del paper)
    │
    │   # ── Anexo mecanismo independiente — NO está en 00_master.R ──
    ├── 15_cot_mechanism.R                # Leveraged funds, MSCI EM INDEX (#244042, ICE)
    └── 16_vix_leveraged_check.R          # Exploratorio: leveraged funds en VIX futures vs. Crisis_t
```

Los scripts de anexo (COT/leveraged funds, confounders D/E) usan una fuente de datos deliberadamente independiente del BIS LBS y no reemplazan las proxies del resultado central — ver `docs/resultados_y_robustez.md` §6-7 para el detalle de por qué quedan fuera del pipeline principal.

### Outputs del pipeline

```
data/
├── interim/
│   ├── bis_panel_raw.csv / lbs_panel_raw.csv     # Datos crudos API BIS
│   ├── bis_panel_clean.csv / lbs_panel_clean.csv # Panel completo con features (position × sector)
│   ├── lbs_global_delta.csv / lbs_global_delta_net.csv  # Benchmarks globales
│   ├── lbs_net_flows.csv                         # Flujos netos (assets − liabilities)
│   ├── bis_coverage_report.csv / lbs_coverage_report.csv / merge_coverage_report.csv
│   ├── cluster_assignments*.csv                  # Asignación k-means k=4 (EME/AE/combinado)
│   └── proxy_diagnostics.csv                      # Estadísticas descriptivas de proxies
│
└── processed/
    ├── imf_equity_quarterly.csv / imf_macro_controls_quarterly.csv / imf_ae_quarterly.csv
    ├── panel_master.csv                  # Panel Toledo × BIS mergeado
    ├── panel_master_extended.csv         # + Y alternativos, work760
    ├── panel_master_proxies.csv          # + proxies algorítmicas, JK shocks y rezagos — INPUT de 05/07b/07c/08/09/10/11/12
    └── panel_master_proxies_ext.csv      # Superset de panel_master_proxies.csv + bank_inflows_760, total_inflows_760, emp_mean, emp_max — INPUT de 06
```

`panel_master_proxies_ext.csv` contiene todas las columnas de `panel_master_proxies.csv` más las variables usadas solo en `06`; si hay que compartir un único CSV que reproduzca todas las estimaciones, es ese.

---

## Resultados principales

**Panel base:** 19 EME, flujos de portafolio de equity trimestrales (IMF BOP, BPM6), 2000Q1–2024Q4, N=1741 (muestra `A_speed`) / N=1636 (muestra `A_herding`).

### Resultado central: `r_t × A_herding × Crisis`

| Especificación | γ | SE | Sig. | N |
|---|---|---|---|---|
| Pooled, sin régimen (M3) | −6.502 a −6.914 | 2.83–3.09 | ** | 1636 |
| Triple con Crisis (MT2) | −9.581 | 4.069 | ** | 1636 |
| Triple + push factors (MT5, script `17`) | −8.831 | 4.487 | * | 1636 |
| Falsificación AE (mismo modelo, muestra AE) | +179.99 | 174.96 | no interpretable | 1012 |

El canal de herding se activa y se hace más negativo (mayor amplificación) condicional a crisis financiera global — el patrón de threshold crossing que predice la Proposición 3 del modelo teórico. La muestra de economías avanzadas no reproduce el efecto (aunque el SE es demasiado grande para leerlo como evidencia fuerte de ausencia).

### `A_speed`: canal secundario, sin evidencia de amplificación

No muestra amplificación en pool, en crisis, ni en la submuestra NBFI. El único resultado significativo es la interacción con el shock JK-CBI (+5.401**, mediana) — "buenas noticias" con alta velocidad algorítmica atenúan la salida de capitales, coherente con un canal de *price discovery*, no de herding.

### Batería de robustez

| Test | Resultado | Veredicto |
|---|---|---|
| Oster (2019), δ crítico | 38.2 (umbral δ≥1) | ✅ Robusto |
| Falsificación EME vs. AE | γ_EME=−9.58\*\* vs. γ_AE no interpretable | ✅ Robusto |
| Confounders (GFC/carry/risk-off/fundamentals) individuales | −8.615\*\* a −12.347\*\* | ✅ Robusto |
| Confounders todos juntos (saturado) | −10.695\* | ⚠️ Frágil — pierde un nivel de significancia |
| JK × `A_speed` (07b) | CBI (mediana) = +5.401\*\*, MP ns | ✅ Corrido |
| JK × `A_herding` (07c) | MP sign restr. −11.40 (9.16), CBI sign restr. −20.78 (13.00), MP mediana −8.63 (9.57), CBI mediana −17.12 (9.98) — ninguna significativa | ⚠️ Inconcluso, mismo signo que el benchmark en las 4 series |
| NBFI submuestra (12) | Ni `A_speed` ni `A_herding` significativos, N=90 | ⚠️ Preliminar (una sola corrida) |
| Shift-share COT | 92% de la varianza es temporal, conducido por China | ❌ Descartado como identificación |
| COT/leveraged funds (anexo) | Triple −157.6 a −176.3, signo estable, ns | 🟣 Sugestivo, no confirmatorio |
| Frecuencia de agregación | `A_speed` 99.3%, `A_herding` 88% varianza within-country | ✅ OK |
| Correlación proxy-confounder | <0.14 con VIX, reservas, spread | ✅ OK |

Detalle completo (interpretación económica, redacción sugerida para el paper, qué queda afuera y por qué) en [`docs/resultados_y_robustez.md`](docs/resultados_y_robustez.md).

### Diagrama de relaciones y robustez

```mermaid
%%{init: {"flowchart": {"curve": "basis", "nodeSpacing": 45, "rankSpacing": 55}, "themeVariables": {"fontSize": "16px"}} }%%
flowchart TD

    SHOCK["Shock de politica monetaria de EE.UU.<br/>sorpresa de alta frecuencia, r_t"]

    SHOCK --> FONDOS["Fondos algoritmicos en la periferia<br/>procesan la senal con errores de pronostico<br/>mas o menos correlacionados entre si"]

    FONDOS --> FUND{"Fundamentales del pais<br/>sanos o deteriorados?"}

    FUND -- "sanos<br/>senales locales precisas" --> NORMAL["Regimen normal<br/>los errores idiosincraticos se cancelan:<br/>los fondos leen fundamentales, no se copian"]
    FUND -- "deteriorados<br/>senales locales ruidosas" --> CRISIS["Regimen de crisis<br/>el error comun sobrevive a la agregacion:<br/>los fondos se mueven todos juntos"]

    NORMAL --> ATENUA["Efecto atenuado o nulo<br/>sobre el flujo de portafolio"]
    CRISIS --> AMPLIFICA["Efecto amplificado<br/>sobre el flujo de portafolio"]

    ATENUA --> RESULTADO
    AMPLIFICA --> RESULTADO["Resultado central estimado<br/>r_t x A_herding x Crisis = -9.6** a -11.1**<br/>19 EME, 2000Q1-2024Q4"]

    RESULTADO --> R1["Selección sobre no observables<br/>Oster 2019"]
    RESULTADO --> R2["Especificidad geografica<br/>EME vs. economias avanzadas"]
    RESULTADO --> R3["Explicaciones alternativas<br/>GFC, carry trade, risk-off, fundamentals"]
    RESULTADO --> R4["Fuente de datos independiente<br/>posiciones CFTC/OFR en futuros"]
    RESULTADO --> R5["Descomposicion del shock<br/>Jarociniski-Karadi"]

    R1 --> V1["Robusto<br/>no observables pesarian 38x mas que los observables"]
    R2 --> V2["Robusto<br/>el efecto no aparece en economias avanzadas"]
    R3 --> V3["Matizado<br/>sobrevive uno por uno, se debilita si entran todos juntos"]
    R4 --> V4["Sugestivo, no confirmatorio<br/>mismo signo, sin significancia por bajo poder"]
    R5 --> V5["Inconcluso<br/>mismo signo negativo en las 4 series JK, ninguna significativa"]

    subgraph LEY["Leyenda"]
        direction LR
        L1["Robusto"]
        L2["Matizado / inconcluso"]
        L3["Sugestivo (anexo)"]
        L5["Regimen de crisis"]
    end

    classDef shock fill:#e8eaf6,stroke:#3949ab,stroke-width:1.5px,color:#1a237e
    classDef mech fill:#eceff1,stroke:#546e7a,stroke-width:1.5px,color:#263238
    classDef robusto fill:#dcedc8,stroke:#558b2f,stroke-width:1.5px,color:#33691e
    classDef amplifica fill:#ffcdd2,stroke:#c62828,stroke-width:1.5px,color:#7f0000
    classDef central fill:#fff9c4,stroke:#f9a825,stroke-width:2px,color:#4e3200
    classDef matizado fill:#ffe0b2,stroke:#ef6c00,stroke-width:1.5px,color:#5d3a00
    classDef anexo fill:#e1bee7,stroke:#8e24aa,stroke-width:1.5px,color:#4a148c

    class SHOCK shock
    class FONDOS,FUND,NORMAL mech
    class CRISIS,AMPLIFICA amplifica
    class ATENUA mech
    class RESULTADO central
    class R1,R2,R3,R4,R5 mech
    class V1,V2 robusto
    class V3,V5 matizado
    class V4 anexo
    class L1 robusto
    class L2 matizado
    class L3 anexo
    class L5 amplifica
```

Fuente editable en [`reports/figures/00_diagrama_relaciones_robustez.mmd`](reports/figures/00_diagrama_relaciones_robustez.mmd) (sintaxis Mermaid, renderiza nativamente en GitHub).

---

## Estructura de datos

```
data/
├── external/       <- Fuentes externas (USMPD.xlsx, series COT construidas)
├── interim/        <- Datos intermedios transformados
├── processed/      <- Paneles finales para estimación
└── raw/            <- Datos originales inmutables (panel Toledo, shocks JK, work760, TFF dump)
```

Los CSVs de `interim/` y `processed/` están en `.gitignore`. Para reproducir el pipeline completo desde cero correr `R/00_master.R` con acceso a internet (descarga BIS vía API).

---

## Literatura clave

- Toledo, Dimotta Bré & Montes-Rojas (2026) — modelo teórico DSGE de homogeneidad algorítmica φ (`docs/AI and algorithmic intermediation/`)
- Acosta et al. (2025) — USMPD, sorpresas HF de política monetaria
- Avdjiev et al. (2022, BIS WP 760) — construcción de flujos por sector desde LBS
- Budish, Cramton & Shim (2015) — diseño de mercado y velocidad correlacionada
- Coimbra & Rey (2024) — ciclos financieros con intermediarios heterogéneos
- Fernández & Vicondoa (2026) — comovimiento de spreads EME y ciclo financiero global
- Gabaix & Koijen (2021) — inelastic markets hypothesis
- Jarociński & Karadi (2020) — descomposición MP/CBI
- Jordà (2005) — local projections
- Kalemli-Özcan (2019) — spillovers internacionales de política monetaria de EE.UU.
- Kacperczyk, Van Nieuwerburgh & Veldkamp (2016) — atención y elección de información en fondos
- Nier, Saadi Sedik & Mondino (2014) — sensibilidad no lineal de flujos EME al VIX
- Orlik & Veldkamp (2024) — incertidumbre y precisión de señales state-dependent
- Rey (2015); Miranda-Agrippino & Rey (2020) — ciclo financiero global

---

## Reproducibilidad

**Requisitos:** R ≥ 4.3, paquetes: `tidyverse`, `fixest`, `modelsummary`, `gt`, `slider`, `zoo`, `factoextra`, `cluster`, `patchwork`, `ggrepel`, `readxl`, `here`, `lubridate`

**Para reproducir:**
```r
# Desde la raíz del proyecto
source("R/00_master.R")
```

**Modo test** (un solo país, ~30 segundos): en `R/data-ingestion/01_bis_download.R` setear `TEST_MODE <- TRUE` antes de correr el master.

**Para compartir resultados con coautores:** el CSV que reproduce todas las estimaciones es `data/processed/panel_master_proxies_ext.csv` (superset de `panel_master_proxies.csv`). Las salidas de regresión (PNG) están todas en `reports/figures/`, numeradas por script — usar los archivos con prefijo numérico/de letra (`05_`, `07b_`, `07c_`, `08_`, ..., `A_`–`E_`); los archivos sin prefijo en esa carpeta son versiones previas a la convención de numeración y están desactualizados.
