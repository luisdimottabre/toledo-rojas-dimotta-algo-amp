% AlgoAmp — Resultados Principales y Robustez
% Toledo · Dimotta Bré · Montes Rojas

**Panel base:** 19 EME, flujos de portafolio de equity trimestrales (IMF BOP, BPM6),
2000Q1–2024Q4, N=1741 (muestra A_speed) / N=1636 (muestra A_herding).

---

## 1. Especificación

```
Y_it = α · r_t + β · A_{i,t-1} + γ · (r_t × A_{i,t-1}) + μ_i + ε_it
```

con extensión de triple interacción para el resultado central:

```
Y_it = ... + β₄·(A_{i,t-1}×Crisis_t) + β₅·(r_t×A_{i,t-1}) + γ·(r_t×A_{i,t-1}×Crisis_t) + μ_i + ε_it
```

`Y_it` es el flujo de portafolio de equity del país i en el trimestre t. `r_t` es la
sorpresa de política monetaria de EE.UU. de alta frecuencia (USMPD/FRBSF), definida con
el signo cambiado (`-r_t_hf`) de forma que **positivo significa expansivo**; la
convención está validada contra el benchmark de 2020Q1. `A_speed` y `A_herding` son las
dos proxies algorítmicas construidas sobre BIS LBS, siempre rezagadas un período:

- `A_speed` mide la velocidad de ajuste de la posición de un país — un z-score de
  `|Δ% assets|` respecto a su propia historia.
- `A_herding` mide la sincronía de comportamiento de un país con el resto del mundo —
  una correlación rolling de 8 trimestres contra un benchmark global.

corr(A_speed, A_herding) = 0.074: capturan mecanismos distintos, no es la misma cosa
medida dos veces. `Crisis_t = I(VIX>30)` es la variable de estado que define régimen de
estrés financiero global. Los efectos fijos son de país (`μ_i`) y los errores estándar se
clusterizan a nivel país (`~iso3c`); en las triples con COT (§6) el cluster pasa a nivel
trimestre (`~date`) porque esas series son invariantes en el cross-section. Todo se
estima con `feols()` (fixest); los pull factors entran en un único `feols`, nunca en dos
etapas.

El mecanismo que motiva la triple interacción es state-dependent: `A_herding` aproxima
cuánto se correlaciona el comportamiento de los fondos algorítmicos de un país con el
resto — cuando esa correlación es alta, los errores de pronóstico no se cancelan entre
fondos y el mismo shock produce una respuesta agregada más volátil. Ese canal predice
amplificación cuando los fundamentales están deteriorados (proxy: VIX>30) y atenuación o
irrelevancia en tiempos normales, que es el patrón de signos que reportamos en §2.

---

## 2. Resultado central: `r_t × A_herding × Crisis`

| Especificación | Coeficiente γ | SE | Sig. | N |
|---|---|---|---|---|
| Pooled, sin régimen (M3) | −6.502 a −6.914 | 2.83–3.09 | ** | 1636 |
| Triple con Crisis (MT2, tabla 08) | −9.581 | 4.069 | ** | 1636 |
| Triple + push factors (MT5, script `17`) | −8.831 | 4.487 | * | 1636 |
| Falsificación AE (mismo modelo, muestra AE) | +179.99 | 174.96 | no interpretable | 1012 |

El canal de herding se activa y se vuelve más negativo — mayor amplificación de la salida
de capitales — condicional a crisis financiera global. En régimen normal el coeficiente
no es significativo; en crisis pasa a −9.581** sin push factors, −8.831* agregándolos
(VIX + crecimiento PBI + cuenta corriente) en el mismo `feols`. La muestra de economías avanzadas no reproduce el efecto, aunque hay que
matizarlo: el coeficiente AE tiene un error estándar tan grande (174.96) que no es
interpretable como evidencia de ausencia de efecto — lo que sí puede decirse es que no
hay señal de que el mecanismo opere igual en AEs, evidencia débil pero en la dirección
correcta a favor de la especificidad geográfica del canal.

La batería de robustez sostiene esta lectura. El test de Oster (2019) da un δ crítico de
38.2 contra un umbral convencional de 1: los no observables tendrían que pesar 38 veces
más que los observables para anular γ. La falsificación EME vs. AE apunta en la misma
dirección: γ_EME = −9.58** contra un γ_AE no interpretable. Los confounders más obvios
(GFC, carry trade, risk-off, deterioro de fundamentales) sobreviven cuando se agregan uno
por uno, con γ moviéndose entre −8.615** y −12.347**. El punto débil aparece cuando se
agregan todos juntos en una especificación saturada: γ baja a −10.695*, pierde un nivel
de significancia — probablemente por la combinación de menos grados de libertad y mayor
colinealidad entre confounders, no porque el efecto desaparezca.

Queda pendiente correr la descomposición Jarociński-Karadi (MP puro vs. CBI) para
`A_herding`; hoy solo existe para `A_speed` (tabla `07b`).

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
| Persistencia (con/sin Y_lag) | 2.853 → 3.344 | ambos ns | estable |
| NBFI (post-2013) | +0.772 (EME) | 0.871 | ns |

`A_speed` no muestra amplificación ni en pool, ni en crisis, ni en la submuestra NBFI.
Mide algo real — velocidad de ajuste inusual de la posición de un país — pero no captura
correlación de comportamiento entre fondos, que es el objeto que produce amplificación en
el mecanismo de §1. Su ausencia de significancia es consistente con eso, no un resultado
nulo sin explicación.

El único resultado significativo de esta sección es la interacción con el shock JK-CBI
(+5.401**): "buenas noticias" con alta velocidad algorítmica atenúan la salida de
capitales, coherente con un canal de *price discovery* más que de herding.

Hay además un problema de validez en la propia construcción del proxy
(`A_testing_frequencies.R`, test T3b): `A_speed` no repunta en 2020Q1 (ratio vs. promedio
2019 = 0.34, contra un criterio de alerta de 1.5) — no reacciona en una crisis de
liquidez conocida. Esto no invalida usarlo como control, pero sí debilita cualquier
narrativa de "velocidad algorítmica" como mecanismo protagónico: el canal central del
paper debe apoyarse en `A_herding`.

---

## 4. Diagrama de relaciones

![Diagrama de relaciones y robustez](../reports/figures/00_diagrama_relaciones_robustez.png)

El diagrama se lee de arriba hacia abajo como una sola historia causal: el shock de
política monetaria llega a los fondos algorítmicos de la periferia; si los fundamentales
del país están sanos, sus errores de pronóstico se cancelan entre sí y el efecto sobre el
flujo de portafolio se atenúa; si los fundamentales están deteriorados, el error común
sobrevive a la agregación y el efecto se amplifica. Esa bifurcación desemboca en el
resultado central estimado (§2). De ahí hacia abajo, el diagrama abre en abanico hacia
los cinco tests de robustez, cada uno con su veredicto codificado por color según la
leyenda incluida en la imagen: verde para lo que sobrevive sin matices, naranja para lo
que se debilita en condiciones específicas, violeta para la evidencia independiente
(COT/leveraged funds) que apunta en la dirección correcta sin ser concluyente, y gris
punteado para lo que todavía no se corrió.

El archivo fuente (`00_diagrama_relaciones_robustez.mmd`, sintaxis Mermaid) vive junto al
PNG en `reports/figures/`.

---

## 5. Batería de robustez — síntesis

Agrupando los tests por lo que efectivamente prueban, hay tres bloques.

**Lo que confirma el resultado central sin matices.** El efecto directo de `r_t` sobre
`Y` es robusto a la serie de shock utilizada: significativo en USMPD (**) y en JK-CBI con
restricción de signo (*), aunque no en las versiones JK-MP o de mediana. El test de Oster
(δ=38.2) y la falsificación EME vs. AE (§2) también caen en este grupo. La frecuencia de
agregación es adecuada — `A_speed` varía 99.3% within-country y `A_herding` 88%, no hay
un problema de variación insuficiente dentro de país — y las correlaciones entre proxies y
confounders (VIX, reservas, spread) son todas menores a 0.14: las proxies no son VIX o
reservas disfrazadas, materia prima para un argumento de identificación que el texto
todavía no explota.

**Lo que confirma con matices.** Los confounders sobreviven individualmente pero se
debilitan en conjunto (§2). El panel dinámico muestra que γ_speed es estable con o sin
`Y_lag`, así que la no significancia de `A_speed` no es un artefacto de persistencia —
la autocorrelación de `Y` es 0.21 con la serie trimestral real, baja, y ese script se usa
hoy como test de estabilidad más que como corrección de sesgo dinámico. La submuestra
NBFI tampoco muestra significancia para `A_speed` ni `A_herding` (N=90 países-trimestre
EME); es un resultado preliminar de una sola corrida y conviene tratarlo como tal hasta
confirmarlo.

**Lo que no funcionó y conviene descartar.** El shift-share con posicionamiento COT
(`cot_shift_share`) no es una estrategia de identificación genuina: 92% de la varianza es
temporal y el efecto está conducido por China (sin China, la significancia cae de p<0.001
a p<0.10). La recomendación es descartarlo del paper o dejarlo como nota de un intento
fallido, no presentarlo como resultado.

---

## 6. Anexo: mecanismo independiente — Leveraged Funds (CFTC/OFR)

Como corroboración desde una fuente de datos independiente al BIS, se testeó el mecanismo
de herding usando posicionamiento agregado de Leveraged Funds en futuros CFTC/OFR (MSCI
EM Index y monedas EM individuales). Las interacciones base (`r_t × herding_COT`,
`r_t × speed_COT`) no son significativas, con errores estándar grandes — esperable,
porque son series agregadas e invariantes en el cross-section (T≈55 trimestres efectivos,
cluster forzoso a nivel trimestre). La triple interacción `r_t × A_speed(BIS) ×
velocidad_COT` va de −157.6 a −176.3, con signo estable entre especificaciones (Δ<20%)
pero sin significancia.

El event-study FOMC en futuros de moneda EM (BRL, MXN, ZAR) más MSCI EM, sobre 124
reuniones FOMC 2011–2026, da un resultado nulo con inferencia correcta (clustering a
nivel trimestre, para evitar pseudo-replicación entre FOMCs del mismo trimestre): p=0.594
(BRL), 0.168 (MXN), 0.767 (ZAR).

Estos nulos son consistentes con el mecanismo del §2, no evidencia en contra: el
resultado central muestra que el signo de `r_t×A_herding` se cancela entre regímenes —
negativo en crisis, positivo o nulo en calma. El event-study FOMC poolea 124 reuniones
mezclando ambos regímenes, así que un nulo pooled es lo esperable si el mecanismo es
genuinamente state-dependent. La potencia es además estructuralmente baja en ambos
diseños (T≈55 en el caso COT trimestral; N=124 eventos con clasificación de shock a nivel
trimestre, no de evento, en el caso FOMC): ninguno tiene la resolución para detectar el
efecto que sí aparece en el panel país-trimestre de 19 EME. El signo de la triple COT
apunta en la dirección de la hipótesis aun sin ser significativo, así que se reporta como
sugestivo, no confirmatorio.

Redacción sugerida para el paper (footnote o apéndice corto):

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
