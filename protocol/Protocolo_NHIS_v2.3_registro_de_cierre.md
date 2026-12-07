# Protocolo interno NHIS v2.3 · Registro de cierre

**Fecha:** 6 de diciembre de 2026 · **Responsable:** Abraham Valles

Este registro cierra el análisis. Complementa al v2.2 y no modifica el
borrador v2, la v2 cerrada, la enmienda v2.1 ni el propio v2.2.

## 1. Análisis registrados en el v2.2: cuándo se corrieron

| Análisis | Corrida (UTC−6) | Resultado | Evidencia |
|---|---|---|---|
| (d) Cualquier interrupción de cobertura frente a cobertura todo el año | 5 dic, 21:48 | 8.87 pp (IC 95%: 1.24 a 16.50); n estandarizado = 325 | `results/posthoc_any_gap.csv` |
| (e) Ingreso imputado más empleo | 5 dic, 23:01 | 9.01 pp (IC 95%: −0.50 a 18.52) | `results/income_employment_mi_summary.csv` |

Guardé el v2.2 a las 17:26 del 5 de diciembre y lo subí en el commit
`99fe492` a las 17:27. Los dos análisis se corrieron después.

## 2. Comparación hispana (desviación 1 del v2.2)

La corrí el 6 de diciembre a las 17:39 con el script 18, después del
análisis principal. Apliqué los criterios de NCHS (Parker et al., 2017) a
las cuatro celdas. Tres los cumplieron. La de hispanos sin seguro (n = 48)
pasó tamaño de muestra, n efectivo (31.8) y grados de libertad (10), pero su
IC midió 33.6 pp de ancho y el límite es 30. Por eso no se presenta.
Evidencia: `results/hispanic_descriptive_cells.csv`.

## 3. Comprobaciones que no cambian el estimando

| Script | Fecha (UTC−6) | Qué revisa | ¿Usa el desenlace? |
|---|---|---|---|
| 16 | 5 dic, 22:28 | Estratos, UPM, grados de libertad y `mse = TRUE` | Sí, pero no cambia la estimación |
| 19 | 5 dic, 12:31 | Qué ítems faltan en los tamizajes indeterminados | No |
| 20 (POST HOC) | 6 dic, 19:37 | Tamizajes indeterminados por seguro y año (tabla S12) | No |

El script 20 no estaba registrado antes de correrlo. Lo agregué después de
una revisión simulada; es descriptivo y no toca el desenlace.

## 4. Figura 1

La versión final es del 6 de diciembre a las 18:39 (script 14). El script
solo lee `results/` y no recalcula nada. Cambiaron dos etiquetas: la del eje,
que ahora es general, y la fila de interrupción de cobertura, que nombra su
propia comparación.

## 5. Cambios de redacción del 6 de diciembre

Tras las revisiones simuladas corregí texto, notas de tablas y listas de
verificación. Ninguna estimación cambió.

## 6. Cierre

No haré más análisis antes del envío. Si después hace falta alguno, por
ejemplo porque lo pide un revisor, lo registraré con fecha (v2.4 o en la
respuesta a revisores) y lo marcaré como post hoc.

**Aprobó:** Abraham Valles · 6 de diciembre de 2026
