# Protocolo interno NHIS v2.2 · Registro consolidado

**Fecha:** 5 de diciembre de 2026 · **Responsable:** Abraham Valles

**Reemplaza** a la enmienda v2.1 y al borrador v3 como documento de referencia sobre la ejecución. **No modifica** el borrador v2 ni la v2 cerrada, que se conservan sin cambios.

## 1. Documentos y huellas

| Documento | Creado | Evidencia | MD5 |
|---|---|---|---|
| v2, borrador (fecha de cierre en blanco) | 2 dic 2026, 11:37 | Archivo local; cargado al proyecto a las 12:01 (registro externo) | `5e557a6f94c54086e002057d4116dbe6` |
| v2, cerrada (fecha de cierre: 3 dic 2026) | 3 dic 2026, 10:51 | Archivo local en `private/`, sin modificar desde entonces | `1723d8998591df1f51003834e10fd0d0` |
| Enmienda v2.1 | 5 dic 2026 | Commit `d5f90cc` | — |

El protocolo no se registró externamente.

## 2. Cronología (hora de Monterrey, UTC−6)

| Fecha y hora | Evento | Evidencia |
|---|---|---|
| 2 dic, 11:37 | Borrador v2 | Archivo local |
| 2 dic, 12:01 | Borrador v2 cargado al proyecto | Registro externo |
| 2 dic, 14:15 | Piloto 2023–2024: 139 | `results/pilot_count.csv` |
| 2 dic, 14:30 | Commit del piloto y de la decisión de ciclos | `04ca896` |
| 2 dic | Extensión a 2025 corrida en consola (no se guardó) | Declaración del investigador |
| 3 dic, 10:32 | Extensión a 2025 con script: +61 = 200, con MD5 de los 3 CSV | `results/pilot_2025_run.txt` |
| 3 dic, 10:51 | v2 cerrada | Archivo local |
| 3 dic, 11:34 | Comprobación de cobertura (sin desenlace) | `results/replicate_coverage_check.csv` |
| 3 dic, 12:28 | Análisis principal | `results/primary_analysis.csv` y su log |
| 5 dic, 00:19 – 13:25 | Commits de los análisis, del protocolo y del README | `7e37dc6` … `c48efa9` |

La v2 se cerró **después de conocer los conteos** del piloto (139 y 200) y **antes de analizar el desenlace por grupo de seguro**. La regla de ciclos y los criterios de precisión son idénticos en el borrador y en la cerrada.

## 3. Preespecificado en el borrador v2 (2 de diciembre)

Pregunta, elegibilidad, exposición (`NOTCOV_A`) y desenlace (`TBIEVAL_A = 2`). Regla de ciclos con umbral de 216. Diferencia relevante de 10 pp y ancho máximo del IC del 95% de 20 pp. Diseño (`WTFA_A`/número de ciclos, `PSTRAT`, `PPSU`, `nest = TRUE`, JKn antes de `subset()`). Siete covariables y sus categorías. Estimando estandarizado a los adultos sin seguro, interpretado como asociación. Casos completos. Seis sensibilidades: 18–64 años, 2023–2024, contexto y síntomas, ingreso y empleo, urbanicidad, cobertura estable. Comparación hispana descriptiva, sujeta a criterios de fiabilidad.

**La cerrada agregó:** la regla ante fallos, la comprobación de cobertura antes del desenlace, un análisis secundario que simplifica el modelo paso a paso (región → nacimiento → escolaridad en 2 categorías) y la búsqueda de Google Scholar (incluido Xie et al., PMID 41209367).

## 4. Umbral de 216

n = 1.96² × 0.50 × 0.50 × 2.25 / 0.10² = 216.1, redondeado a 216. El efecto de diseño de 2.25 fue un supuesto. Según el investigador, el cálculo se hizo el 2 de diciembre; se puso por escrito por primera vez en la enmienda v2.1, el 5 de diciembre. El umbral solo sirve para elegir los ciclos. La frase del borrador v3 que dice que la derivación "sigue sin verificarse" es incorrecta.

## 5. Ejecución del análisis principal

2,715 elegibles; 2,700 con exposición y desenlace válidos; 2,651 casos completos (196 sin seguro y 2,455 con seguro). Contraste ajustado: **9.01 pp (IC 95%: −0.56 a 18.57)**, ancho de 19.12 pp. 0 fallos en 1,297 réplicas. Ni la regla ante fallos ni el análisis secundario se activaron.

## 6. Sensibilidades preespecificadas: estado

Las seis se realizaron. Hubo una **decisión de implementación** que la v2 no especificaba: en la sensibilidad de ingreso y empleo se usó **solo el ingreso reportado** (`IMPINCFLG_A = 0`), para no tratar el ingreso imputado como si fuera reportado y para comparar los dos modelos en los mismos participantes. Esto excluyó 505 registros (43 sin seguro) y dejó 2,146 casos. Puede introducir sesgo de selección y reduce la precisión.

## 7. Desviaciones del protocolo

1. **Comparación hispana descriptiva:** estaba preespecificada, no se realizó y no se documentó por qué. Se ejecutará con los criterios de fiabilidad de NCHS (Parker et al., 2017), con fecha posterior al análisis principal, y se documentará si se presenta o no.
2. **Redacción para un IC de más de 20 pp:** se propuso el 3 de diciembre y no se incorporó a la cerrada. No tuvo efecto, porque el ancho fue de 19.12.

## 8. Análisis post hoc

**Realizados:**
- (a) Ingreso con las 10 imputaciones de NCHS y las reglas de Rubin: 8.97 pp (−0.53 a 18.47).
- (b) Raza y origen hispano en 7 categorías (`HISPALLP_A`): 8.64 pp (−0.88 a 18.16).
- (c) Contrastes por año y entre años, crudos y ajustados, con un modelo por año.

Se agregaron después de una revisión interna simulada con IA.

**Registrados hoy, antes de correrlos:**
- (d) Cualquier interrupción de cobertura en 12 meses frente a cobertura todo el año, con la misma estandarización y el mismo jackknife.
- (e) Ingreso imputado más empleo.

Ninguno cambia el análisis principal.

## 9. Correcciones a documentos anteriores

- Borrador v3: no se adopta. Lo sustituye este documento.
- El registro de la decisión de ciclos del 2 de diciembre (commit `04ca896`) dice "The protocol set a threshold of 216 before the pilot". Es correcto: ese día ya existía el borrador v2. No requiere corrección.
- El README y `survey_year_decision.md` dicen que la v2 se cerró el 3 de diciembre: es correcto, y se añadirá la evidencia (hora local del archivo).

**Aprobó:** Abraham Valles · 5 de diciembre de 2026
