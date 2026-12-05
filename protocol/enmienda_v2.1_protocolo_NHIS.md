# Enmienda v2.1 al Protocolo interno NHIS v2

**Fecha de la enmienda:** 5 de diciembre de 2026
**Protocolo enmendado:** Protocolo interno NHIS v2, borrador cargado en el proyecto el 2 de diciembre de 2026 (antes del piloto) y versión cerrada el 3 de diciembre de 2026 (antes del análisis principal). La regla de ciclos y los criterios de precisión son idénticos en ambas versiones.
**Aprobó:** Abraham Valles (investigador responsable)

## 1. Derivación del umbral de 216 (sección 2)

El umbral de 216 adultos sin seguro con respuesta válida se derivó con la aproximación para una sola proporción:

n = 1.96² × 0.50 × 0.50 × 2.25 / 0.10² = 216.1, redondeado a 216.

- 1.96: intervalo de confianza del 95%.
- 0.50: proporción esperada más conservadora.
- 0.10: margen de error de ±10 puntos porcentuales.
- 2.25: efecto de diseño de planificación; fue un supuesto, no una estimación con datos del estudio.

Esta derivación fue la base del umbral, pero no se escribió en la v2. El redondeo estricto hacia arriba da 217, lo que no cambia ninguna decisión, porque los conteos fueron 139 (2023–2024) y 200 (2023–2025). El umbral solo selecciona ciclos; la precisión se juzga con el ancho del IC del 95% de la diferencia ajustada, como ya establecía la v2.

## 2. Análisis añadidos después del análisis principal (post hoc)

Tras la revisión por pares simulada se añadieron, y se reportan como post hoc:

- ingreso familiar con los archivos de imputación múltiple de NCHS (10 imputaciones, reglas de Rubin);
- raza y origen hispano en siete categorías (HISPALLP_A), en lugar del indicador binario de origen hispano;
- contrastes exploratorios por año y entre años, crudos y ajustados.

Ninguno cambia el análisis principal.
