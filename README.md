# toledo-rojas-dimotta-algorithmic-amplification

<a target="_blank" href="https://cookiecutter-data-science.drivendata.org/">
    <img src="https://img.shields.io/badge/CCDS-Project%20template-328F97?logo=cookiecutter" />
</a>

**Flujos de capital algorítmicos y transmisión de política monetaria de EE.UU.: una aproximación de panel**

Investigación empírica sobre cómo la presencia de fondos algorítmicos y cuantitativos amplifica la transmisión de shocks de política monetaria de EE.UU. hacia economías de mercados emergentes (EMEs). El paper construye proxies de comportamiento algorítmico a partir de estadísticas bancarias del BIS e identifica heterogeneidad en la respuesta de flujos de portafolio mediante un panel de efectos fijos con interacciones.

**Autores:** Fernando Toledo · Gabriel Montes Rojas · Luis DiMotta  
**Institución:** FCE-UBA / UNLP  

---

## Modelo principal

```
Y_{it} = α·r_t + β·A_{i,t-1} + γ·(r_t × A_{i,t-1}) + μ_i + ε_{it}
```

- `Y_{it}` — flujos de portafolio de equity (USD bn), fuente: WDI
- `r_t` — sorpresa de política monetaria HF (MP1, USMPD/FRBSF — Acosta et al. 2025)
- `A_{it}` — proxies algorítmicas construidas sobre BIS LBS (ver abajo)
- `μ_i` — efectos fijos de país; SE clusterizados a nivel país

---

## Fuentes de datos

| Fuente | Descripción | Archivo |
|---|---|---|
| BIS LBS (`WS_LBS_D_PUB`) | Locational Banking Statistics — perspectiva contraparte. Assets/liabilities × total/bancos/NBFI | `data/interim/lbs_panel_clean.csv` |
| USMPD / FRBSF | Sorpresas MP intradiarias (MP1, ED1-ED4). Acosta et al. (2025) | `data/external/USMPD.xlsx` |
| Jarociński-Karadi | Descomposición MP/CBI por restricciones de signo y mediana | `data/raw/shocks_fed_jk_t.csv` |
| WDI (Banco Mundial) | Panel macroeconómico de Toledo — 20 EMEs, 2000–2024 | `data/raw/panel_trimestral.csv` |

---

## Proxies algorítmicas

Construidas sobre BIS LBS assets totales (inflows) y flujos netos (assets − liabilities):

| Proxy | Construcción | Interpretación |
|---|---|---|
| `A_speed` | z-score país-específico de \|Δ% assets\| | Velocidad de ajuste inusual |
| `A_herding` | Correlación rolling 8Q entre Δ% país y benchmark global | Sincronía de manada |
| `A_speed_net` | z-score de \|Δ% flujo neto\| | Velocidad en posición neta |
| `A_herding_net` | Correlación rolling 8Q entre flujo neto y benchmark neto | Sincronía en posición neta |

Correlaciones pairwise entre proxies < 0.3 — capturan mecanismos distintos sin redundancia.

**Nota sobre desglose sectoral:** la LBS separa bancos y NBFI (hedge funds, fondos de inversión, SPVs). Se usa `total` como proxy base por continuidad temporal (la actividad algorítmica pre-2008 vivía embebida en banca de inversión; el Volcker Rule forzó la migración a NBFI post-2013). NBFI se usa como validación en submuestra 2013–2024.

---

## Pipeline de análisis

El pipeline se ejecuta desde `R/00_master.R`. Requiere un `.Rproj` o `.here` en la raíz para que `here::here()` resuelva los paths correctamente.

```
R/
├── 00_master.R                          # Orquestador — corre el pipeline completo
│
├── data-ingestion/
│   ├── 01_bis_download.R                # Descarga BIS LBS vía SDMX REST API
│   ├── 02_merge_toledo_bis.R            # Merge panel Toledo × BIS + flujos netos
│   ├── 03c_prep_jk_shocks.R            # Agrega shocks Jarociński-Karadi
│   ├── 04_usmpd_merge.R                 # Agrega sorpresas HF USMPD, construye interacciones
│   └── xml_processor.R                  # Utilidades para parseo de XML (SEC EDGAR)
│
├── proxy-engineering/
│   ├── 03_build_proxies.R               # Construye A_speed, A_herding y versiones netas
│   ├── 04b_clustering_exploration.R     # K-means k=4, elbow/silhouette, visualizaciones
│   └── 04c_cluster_characterization.R  # Composición sectorial LBS por cluster + NBFI share
│
└── estimation/
    ├── 05_panel_estimation.R            # Modelos M1–M9, efectos marginales, regímenes, placebo
    ├── 06_panel_estimation_ext.R        # Robustez con variables dependientes alternativas
    └── 07_estimation_jk.R              # Robustez con series JK, interacción shock × cluster
```

### Outputs del pipeline

```
data/
├── interim/
│   ├── lbs_panel_raw.csv               # Datos crudos API BIS
│   ├── lbs_panel_clean.csv             # Panel completo con features (position × sector)
│   ├── lbs_global_delta.csv            # Benchmark global por posición
│   ├── lbs_global_delta_net.csv        # Benchmark global neto
│   ├── lbs_net_flows.csv               # Flujos netos (assets − liabilities)
│   ├── lbs_coverage_report.csv         # Diagnóstico de cobertura BIS
│   ├── cluster_assignments.csv         # Asignación k-means k=4 por país
│   └── proxy_diagnostics.csv           # Estadísticas descriptivas de proxies
│
└── processed/
    ├── panel_master.csv                 # Panel Toledo × BIS mergeado
    ├── panel_master_proxies.csv         # + proxies algorítmicas y rezagos
    └── panel_master_proxies_jk.csv     # + shocks JK + asignación de cluster
```

---

## Resultados principales

**Efecto directo del shock:** −4.7 a −7.9 USD bn, significativo al 1% en todas las especificaciones. Robusto a la serie de shock utilizada (USMPD, JK-MP, JK-CBI).

**Heterogeneidad por régimen (resultado central):**

| Período | r_t × A_speed | Interpretación |
|---|---|---|
| Crisis (2008-09, 2020-21) | −2.903 | Amplificación algorítmica |
| Normal | +7.403 | Price discovery |

La insignificancia full-sample refleja la cancelación entre ambos regímenes, no ausencia de efecto. Consistente con Toledo (2024, Prop. 3): el umbral de amplificación φ* cae cuando los fundamentales se deterioran.

**Robustez JK:** el componente CBI (mediana) × A_speed = +9.671** — shocks de "buenas noticias" con alta velocidad algorítmica amortiguan la salida de capitales.

---

## Estructura de datos

```
data/
├── external/       <- Fuentes externas (USMPD.xlsx, Form ADV SEC)
├── interim/        <- Datos intermedios transformados
├── processed/      <- Paneles finales para estimación
└── raw/            <- Datos originales inmutables (panel Toledo, shocks JK)
```

Los CSVs de `interim/` y `processed/` están en `.gitignore`. Para reproducir el pipeline completo desde cero correr `R/00_master.R` con acceso a internet (descarga BIS vía API).

---

## Literatura clave

- Acosta et al. (2025) — USMPD, sorpresas HF de política monetaria
- Avdjiev et al. (2022, BIS WP 760) — construcción de flujos por sector desde LBS
- Brogaard et al. (2014) — trading algorítmico y transmisión de shocks
- Brunnermeier & Pedersen (2009) — liquidez de mercado y de financiamiento
- Chari (2023) — riesgo global, NBFI y vulnerabilidades EME
- Fratzscher (2012) — flujos de capital globales y factores comunes
- Gertler & Karadi (2015) — identificación HF de política monetaria
- Jarociński & Karadi (2020) — descomposición MP/CBI
- Jordà (2005) — local projections

---

## Reproducibilidad

**Requisitos:** R ≥ 4.3, paquetes: `tidyverse`, `fixest`, `modelsummary`, `gt`, `slider`, `zoo`, `factoextra`, `cluster`, `patchwork`, `ggrepel`, `readxl`, `here`, `lubridate`

**Para reproducir:**
```r
# Desde la raíz del proyecto
source("R/00_master.R")
```

**Modo test** (un solo país, ~30 segundos): en `R/data-ingestion/01_bis_download.R` setear `TEST_MODE <- TRUE` antes de correr el master.

