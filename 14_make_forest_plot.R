# Figura tipo forest: diferencia ajustada en todos los análisis.
# Lee los resultados guardados en results/; no recalcula nada.
# Instala ggplot2 una sola vez si no lo tienes: install.packages("ggplot2")
library(ggplot2)

# --- 1. Función para leer un resultado -------------------------------------
# Cada CSV de resultados tiene una fila. Los nombres de columna varían un poco
# entre scripts, así que la función acepta cuál columna usar para los límites.
leer <- function(archivo, etiqueta, grupo,
                 col_inf = "ci_lower_pp", col_sup = "ci_upper_pp", filtro = NULL) {
  r <- read.csv(file.path("results", paste0(archivo, ".csv")))
  if (!is.null(filtro)) r <- r[r$model == filtro, ]      # para tablas de varias filas
  stopifnot(nrow(r) == 1)                                   # debe quedar exactamente una
  data.frame(etiqueta = etiqueta, grupo = grupo,
             n_sin_seguro = r$n_uninsured,
             diferencia = r$difference_pp,
             inferior = r[[col_inf]], superior = r[[col_sup]])
}

# --- 2. Todas las estimaciones, en el orden en que se mostrarán -------------
datos <- rbind(
  leer("primary_analysis", "Primary analysis, 2023–2025", "Primary"),
  leer("sensitivity_2023_2024", "2023–2024 only", "Planned"),
  leer("sensitivity_age_18_64", "Ages 18–64", "Planned"),
  leer("sensitivity_stable_coverage", "Stable coverage", "Planned"),
  leer("sensitivity_context_symptoms", "Added injury context and symptom profile", "Planned"),
  leer("sensitivity_income_employment_base", "Observed-income subset, base model", "Planned"),
  leer("sensitivity_income_employment", "Observed-income subset, added income and employment", "Planned"),
  leer("sensitivity_urbanicity_base", "2024–2025 subset, base model", "Planned"),
  leer("sensitivity_urbanicity", "2024–2025 subset, added urbanicity", "Planned"),
  leer("income_mi_summary", "Added multiply imputed income", "Post hoc",
       col_inf = "lower_95_pp", col_sup = "upper_95_pp"),
  leer("income_employment_mi_summary", "Added multiply imputed income and employment", "Post hoc",
       col_inf = "lower_95_pp", col_sup = "upper_95_pp"),                          # Paso 14
  leer("race_sensitivity_summary", "Race and Hispanic origin, 7 categories", "Post hoc",
       filtro = "Race and Hispanic origin"),
  leer("posthoc_any_gap", "Any coverage gap vs insured all year", "Post hoc")   # Paso 11
)

# Etiqueta final con el n del grupo estandarizado; el factor fija el orden de arriba hacia abajo
datos$fila <- sprintf("%s (n = %d)", datos$etiqueta, datos$n_sin_seguro)
datos$fila <- factor(datos$fila, levels = rev(datos$fila))
datos$grupo <- factor(datos$grupo, levels = c("Primary", "Planned", "Post hoc"))

print(datos[, c("etiqueta", "grupo", "n_sin_seguro", "diferencia", "inferior", "superior")],
      digits = 4, row.names = FALSE)   # revisa estos números antes de usar la figura

# --- 3. La figura -----------------------------------------------------------
figura <- ggplot(datos, aes(x = diferencia, y = fila)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.4) +                       # sin diferencia
  geom_vline(xintercept = 10, colour = "grey40", linewidth = 0.4, linetype = "dashed") + # relevante
  geom_linerange(aes(xmin = inferior, xmax = superior), linewidth = 0.5) +              # intervalo
  # forma y relleno por grupo: rombo negro (principal), círculo negro (planeado), círculo blanco (post hoc)
  geom_point(aes(shape = grupo, fill = grupo), size = 2.6, stroke = 0.7) +
  scale_shape_manual(values = c(Primary = 23, Planned = 21, "Post hoc" = 21), name = NULL) +
  scale_fill_manual(values = c(Primary = "black", Planned = "black", "Post hoc" = "white"), name = NULL) +
  scale_x_continuous(breaks = seq(-10, 30, 10)) +
  labs(x = "Difference in no professional evaluation, uninsured minus insured\n(percentage points)",
       y = NULL) +                                  # "\n" parte el título en dos líneas
  theme_minimal(base_size = 9) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "bottom",
        # negritas solo en la etiqueta del análisis principal
        axis.text.y = element_text(face = rev(ifelse(datos$grupo == "Primary", "bold", "plain"))))

# --- 4. Guardar -------------------------------------------------------------
dir.create("docs", showWarnings = FALSE)

# PDF con Quartz, el motor de gráficos de macOS (respeta el guion largo, no necesita XQuartz)
grDevices::quartz(type = "pdf", file = "docs/figure1_forest.pdf", width = 7, height = 4.6)
print(figura)
dev.off()

ggsave("docs/figure1_forest.tiff", figura, width = 7, height = 4.6, dpi = 600, compression = "lzw")
ggsave("docs/figure1_forest.png", figura, width = 7, height = 4.6, dpi = 200)
cat("Figure saved in docs/\n")
