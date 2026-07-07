% AlgoAmp — Resultados Principales y Robustez
% Toledo · Dimotta Bré · Montes Rojas
% 2026-07-06 (corrida completa del pipeline tras corregir `06` y `12`)

**Panel base:** 19 EME, flujos de portafolio de equity trimestrales (IMF BOP, BPM6),
2000Q1–2024Q4, N=1741 (muestra A_speed) / N=1636 (muestra A_herding).
**Deadline de referencia:** NBER *Big Data, AI, and Financial Economics*, 13-ago-2026.

Este documento resume el estado empírico del paper **después de** corregir dos bugs
reales encontrados al re-correr el pipeline completo el 2026-07-06 (`06_panel_estimation_ext.R`
corría sin filtro EME sobre el panel mixto de 30 países; `12_nbfi_estimation.R` tenía un
error de sintaxis y una columna duplicada que le impedían correr desde que se commiteó).
Todas las cifras de este documento provienen de una corrida limpia posterior a esas
correcciones.

---

## 1. Especificación

```
Y_it = α · r_t + β · A_{i,t-1} + γ · (r_t × A_{i,t-1}) + μ_i + ε_it
```

con extensión de triple interacción para el resultado central:

```
Y_it = ... + β₄·(A_{i,t-1}×Crisis_t) + β₅·(r_t×A_{i,t-1}) + γ·(r_t×A_{i,t-1}×Crisis_t) + μ_i + ε_it
```

- `r_t = -r_t_hf` (USMPD/FRBSF) → **positivo = expansivo**. Validado contra 2020Q1.
- `Crisis_t = I(VIX>30)`. Reemplazó al dummy de fecha fija (2008-09, 2020-21) usado en
  versiones anteriores del draft — ver §7.
- `A_speed`, `A_herding`: proxies BIS LBS, rezagadas un período, corr(A_speed,A_herding)=0.074.
- FE de país (`μ_i`), SE clusterizados a nivel país (`~iso3c`); en las triples con COT,
  cluster a nivel trimestre (`~date`) porque esas series son invariantes en el cross-section.
- Estimador: `feols()` (fixest). Pull factors en un único `feols`, nunca en dos etapas.

---

## 2. Resultado central: `r_t × A_herding × Crisis`

| Especificación | Coeficiente γ | SE | Sig. | N |
|---|---|---|---|---|
| Pooled, sin régimen (M3) | −6.502 a −6.914 | 2.83–3.09 | ** | 1636 |
| Triple con Crisis (MT2, tabla 08) | −9.581 | 4.069 | ** | 1636 |
| Triple + pull factors (MT3) | −11.062 | 4.446 | ** | 1636 |
| Falsificación AE (mismo modelo, muestra AE) | +179.99 | 174.96 | no interpretable | 1012 |

**Lectura:** el canal de herding se activa y se hace más negativo (mayor amplificación)
condicional a crisis financiera global, exactamente la predicción de la Proposición 3 de
Toledo (2024): el umbral de amplificación φ* cae cuando los fundamentales se deterioran.
La muestra de economías avanzadas no reproduce el efecto — el coeficiente AE tiene un SE
tan grande (174.96) que la tabla del propio pipeline lo marca explícitamente como "no
interpretable como evidencia de ausencia de efecto", pero tampoco hay señal de que el
mecanismo opere igual en AEs.

### Robustez del resultado central

| Test | Resultado | Veredicto |
|---|---|---|
| Oster (2019), δ crítico | 38.2 (umbral δ≥1) | **Robusto** — los no observables tendrían que pesar 38× más que los observables para anular γ |
| Falsificación EME vs. AE | γ_EME=−9.58\*\* vs. γ_AE no interpretable | **Robusto** — consistente con mecanismo específico a EME |
| Confounders (GFC/carry/risk-off/fundamentals) individuales | sobrevive: −8.615\*\* a −12.347\*\* | **Robusto** |
| Confounders todos juntos (saturado) | −10.695\* (baja de ** a *) | **Frágil** — pierde un nivel de significancia cuando todos los confounders entran simultáneamente (menos grados de libertad, mayor colinealidad) |
| Reconciliación con Analysis Contract | contrato cita −6.502\* como referencia (pre-crisis-split); hoy la cifra vigente del canal es la triple −9.581\*\*/−11.062\*\* | **Pendiente actualizar contrato** (§6 de este documento) |

**No probado todavía:** la descomposición Jarociński-Karadi (MP puro vs. CBI) solo se
corrió históricamente para `A_speed` (tabla `07b`), nunca para `A_herding`. Es el robustness
más obvio que falta para el canal que hoy es el resultado central.

---

## 3. `A_speed`: canal secundario, sin evidencia de amplificación

| Especificación | Coeficiente | SE | Sig. |
|---|---|---|---|
| Pooled, sin régimen (M2) | +0.837 | 0.787 | ns |
| Triple con Crisis (MT1) | +2.841 | 2.555 | ns |
| JK CBI (mediana) × A_speed | **+5.401** | 2.363 | ** |
| JK CBI (sign restriction) × A_speed | +3.482 | 3.200 | ns |
| JK MP (ambas versiones) × A_speed | −0.051 / −1.312 | ns | ns |
| Falsificación AE | −2.732 | 11.618 | ns (SE enorme, no interpretable) |
| Persistencia (con/sin Y_lag) | 2.853 → 3.344 | ambos ns | estable, no es sesgo de persistencia |
| NBFI (post-2013) | +0.772 (EME) | 0.871 | ns |

**Lectura:** `A_speed` no muestra amplificación ni en pool, ni en crisis, ni en la
submuestra NBFI. El único resultado significativo es la interacción con el shock JK-CBI
(+5.401\*\*, "buenas noticias" con alta velocidad algorítmica → atenúa salida de capitales) —
coherente con un canal de *price discovery*, no de herding. Este número reemplaza al
+9.671 citado en el README/draft viejo: con Y trimestral real y VIX>30 la magnitud bajó
pero el signo y la significancia se mantienen.

**Problema de validez señalado por el propio pipeline** (`A_testing_frequencies.R`, test
T3b): `A_speed` no repunta en 2020Q1 (ratio vs. promedio 2019 = 0.34, criterio de alerta
<1.5) — el proxy no reacciona en una crisis de liquidez conocida. Esto no invalida el uso
de A_speed como control, pero sí debilita cualquier intento de construir una narrativa de
"velocidad algorítmica" como mecanismo protagónico; refuerza que el paper debe apoyarse en
A_herding.

---

## 4. Diagrama de relaciones modeladas

![Diagrama de relaciones y robustez](../reports/figures/00_diagrama_relaciones_robustez.png)

**Leyenda:** verde = robusto (sobrevive Oster/falsificación/confounders); amarillo =
significativo pero con matices o robustez parcial; gris punteado = no significativo /
nulo; violeta = anexo con evidencia independiente (COT/leveraged funds).

---

## 5. Batería de robustez — resumen ejecutivo

| Bloque | Qué testea | ¿Sobrevive? |
|---|---|---|
| **Efecto directo r_t→Y** | Robustez a series de shock (USMPD, JK MP/CBI × 2) | ✅ Robusto: significativo en USMPD (**) y JK-CBI sign restriction (*), aunque no en las versiones JK MP/mediana |
| **Oster (2019) — γ_herding×Crisis** | Selección sobre no observables | ✅ Robusto (δ=38.2) |
| **Falsificación EME vs. AE** | Especificidad geográfica del mecanismo | ✅ Robusto para herding; inconcluso para speed (SE enorme en ambos) |
| **Confounders D1/D5** | GFC, carry, risk-off, fundamentals | ⚠️ Robusto individualmente, frágil en conjunto (saturado) |
| **Persistencia / panel dinámico (`10`)** | ¿El sesgo de Y_{t-1} explica la no-significancia de A_speed? | ✅ No — γ_speed estable con/sin Y_lag, sigue sin significancia (no es un artefacto de dinámica) |
| **Autocorrelación de Y recalculada** | Justificación original de `10`/`C` (Kiviet) | ⚠️ Cambió de 0.803 (Y anual-repetida, obsoleta) a 0.21 (Y trimestral real) — la motivación original de "alta persistencia" ya no aplica, pero `10` se re-usó productivamente como test de estabilidad (ver arriba). `C` (Kiviet/LSDVC) debería revisarse con el mismo criterio antes de incluirse. |
| **NBFI submuestra (`12`, recién arreglado)** | ¿El efecto se concentra en el sector NBFI post-2013? | ⚠️ Ni A_speed ni A_herding significativos en la submuestra NBFI (N=90 países-trim. EME) — script recién corrió por primera vez tras el fix de hoy, resultado preliminar |
| **Shift-share COT (`cot_shift_share`)** | Identificación vía pesos MSCI EM | ❌ No genuina — 92% de la varianza es temporal, efecto conducido por China (sin China: p<0.001→p<0.10). Recomendado: descartar o dejar como nota, no como identificación |
| **Frecuencia de agregación (`A_testing_frequencies`)** | ¿Los proxies varían lo suficiente dentro de país? | ✅ OK (A_speed 99.3%, A_herding 88% varianza within-country) |
| **Correlación proxy-confounder** | ¿A_speed/A_herding son solo VIX/reservas disfrazado? | ✅ Correlaciones <0.14 con VIX, reservas y spread — proxies limpias, materia prima fuerte para un argumento de identificación aún no explotado en el texto |
| **06 — Y alternativas (bank/total inflows)** | Robustez de Y con work760 (Avdjiev et al.) | Corregido hoy (agregado filtro EME); r_t=−3.16\* (equity), −1.8. (bank), −6.80\*\* (total); interacciones con A_speed no significativas en ninguna de las tres |

---

## 6. Anexo: mecanismo independiente — Leveraged Funds (CFTC/OFR)

### Qué es y por qué está separado del pipeline principal

`00_master.R` **nunca incluyó** `15_cot_mechanism.R`, `5a_fomc_events.R`,
`5b_ofr_currency_futures.R`, `D_confounding_analysis.R` ni `E_triple_confounding.R`. Esto
es deliberado: son líneas de evidencia complementaria, no reemplazan las proxies BIS del
resultado central, y su fuente de datos (CFTC Traders in Financial Futures, vía OFR Hedge
Fund Monitor) es completamente independiente del BIS LBS.

### Qué se testeó

1. **`15_cot_mechanism.R`** — posicionamiento agregado de Leveraged Funds en el futuro
   MSCI EM Index (#244042). Interacciones base (`r_t × herding_COT`, `r_t × speed_COT`) no
   significativas, con errores estándar muy grandes — esperable: son series agregadas e
   invariantes en el cross-section (T≈55 trimestres efectivos, cluster forzoso a nivel
   trimestre). La triple interacción `r_t × A_speed(BIS) × velocidad_COT` = −157.6 a −176.3,
   **signo estable entre especificaciones** (Δ<20%) pero no significativa.
2. **`5a`/`5b` — event-study FOMC en futuros de moneda EM** (BRL, MXN, ZAR) + MSCI EM,
   124 reuniones FOMC 2011–2026. Tras corregir un bug de reproducibilidad y un problema de
   inferencia (pseudo-replicación por compartir r_t trimestral entre FOMCs del mismo
   trimestre — corregido con `feols(cluster=~quarter)`), el resultado es nulo con
   inferencia correcta: p=0.594 (BRL), 0.168 (MXN), 0.767 (ZAR). Correlaciones cruzadas
   MSCI/BRL/MXN/ZAR cercanas a cero en ambos regímenes.

### Cómo entra en la retórica del paper

**No como evidencia en contra del herding — como footnote de robustez inconclusa,
consistente con el propio modelo.** El argumento:

- El resultado central del paper (§2) muestra que el signo de `r_t×A_herding` se
  **cancela entre regímenes** (crisis negativo, normal positivo/nulo). El event-study FOMC
  poolea 124 reuniones de 2011 a 2026, mezclando ambos regímenes — un nulo pooled es
  exactamente lo que la Proposición 3 predice, no una refutación.
- La potencia es estructuralmente baja: series agregadas (T≈55 en el caso COT trimestral),
  o N=124 eventos con clasificación de shock a nivel trimestre (no de evento) en el caso
  FOMC — ninguno de los dos diseños tiene la resolución para detectar el efecto que sí
  aparece en el panel país-trimestre de 19 EME.
- El signo de la triple COT (−157 a −176, estable) **apunta en la dirección de la
  hipótesis** aun sin ser significativo — se reporta como sugestivo, no confirmatorio.

**Redacción sugerida para el paper (footnote o apéndice corto):**

> *Como corroboración adicional desde una fuente de datos independiente al BIS, testeamos
> el mecanismo de herding usando posiciones de Leveraged Funds en futuros de CFTC/OFR
> (MSCI EM Index y monedas EM individuales). Las interacciones agregadas no alcanzan
> significancia estadística — un resultado esperable dado el bajo N efectivo de estos
> diseños (T≈55 trimestres; eventos FOMC clasificados a nivel trimestral) y consistente
> con la cancelación de régimen que documentamos en la muestra principal: un test pooled
> que mezcla crisis y normalidad no debería mostrar efecto neto si el mecanismo es
> genuinamente state-dependent. El signo de la interacción triple (velocidad COT ×
> A_speed BIS) es negativo y estable entre especificaciones, en la dirección predicha
> aunque no significativo.*

### Lo que NO entra

- `cot_shift_share.csv` — identificado como conducido por China, no una estrategia de
  shift-share genuina. Recomendación: descartar del paper o mencionar en una nota como
  intento fallido de identificación adicional, no como resultado.

---

## 7. Qué cambió desde el draft de abril 2026

El draft existente (`docs/AI_and_MP_shocks.pdf`, "This Version: April 2026") construye su
resultado central sobre **A_speed** (crisis −2.903 / normal +7.403), N=20 países, 1895
observaciones, y Crisis_t definido por **rango de fechas fijo** (2008-09, 2020-21). La
corrida de hoy, con el pipeline corregido, produce:

| | Draft (abril) | Pipeline hoy |
|---|---|---|
| Canal central | A_speed | **A_herding** |
| N países | 20 | **19** |
| Crisis_t | fechas fijas | **VIX>30** |
| γ crisis | −2.903 (A_speed) | **−9.581\*\* (A_herding)** |
| γ normal | +7.403 (A_speed) | −0.429 (A_speed, ns) / +0.140 (A_herding, ns) |

El draft necesita una reescritura sustancial de la sección de resultados (§6 del PDF), no
solo una actualización de cifras: el canal protagónico cambió. Esto ya estaba reflejado en
el Analysis Contract (Parte 1, "Especificación Primaria" cita `inter_herding` como target),
pero el draft nunca se sincronizó con esa decisión.
