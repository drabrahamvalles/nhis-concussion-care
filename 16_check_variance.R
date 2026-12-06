# Revisión de la varianza del análisis principal (Paso 13). No cambia el análisis principal.
source("R/run_adjusted_analysis.R")

prepared <- prepare_nhis_design(2023:2025, include_outcome = TRUE)
a   <- prepared$adults                 # archivos completos de los tres años
dom <- a[a$in_domain, ]                # los 2,651 casos completos

# --- 1 y 2. Estratos, UPM y grados de libertad ------------------------------
# Con nest = TRUE, una UPM es la combinación estrato + PPSU
upm <- function(x) paste(x$PSTRAT, x$PPSU)
resumen <- data.frame(
  alcance  = c("Archivos completos", "Dominio principal"),
  estratos = c(length(unique(a$PSTRAT)), length(unique(dom$PSTRAT))),
  upm      = c(length(unique(upm(a))),  length(unique(upm(dom))))
)
resumen$gl_diseno <- resumen$upm - resumen$estratos        # regla clásica: UPM - estratos
resumen$gl_replicas <- c(NA, survey::degf(prepared$domain_design))  # lo que usaste (994)
print(resumen, row.names = FALSE)
cat("Réplicas JKn:", ncol(prepared$domain_design$repweights), "\n")
cat("Multiplicador t con 994 gl:", round(qt(0.975, 994), 4),
    "| con gl del diseño:", round(qt(0.975, resumen$gl_diseno[2]), 4), "\n\n")

# --- 4. ¿Se cruzan los códigos de estrato entre años? -----------------------
print(aggregate(PSTRAT ~ SRVY_YR, data = a, FUN = range))  # rango de códigos por año
cruce <- intersect(unique(a$PSTRAT[a$SRVY_YR == 2025]),
                   unique(a$PSTRAT[a$SRVY_YR %in% 2023:2024]))
cat("Estratos de 2025 que comparten código con 2023-2024:", length(cruce), "\n\n")  # debe ser 0

# --- 3. Mismo modelo, réplicas centradas en la estimación completa ----------
design_mse <- prepared$domain_design
design_mse$mse <- TRUE                 # único cambio: centrar en la estimación completa
check <- fit_adjusted_design(design_mse, prepared$covariates, "check_primary_mse")

# --- 5. Grados de libertad de las reglas de Rubin (imputación de ingreso) ----
mi <- read.csv("results/income_mi_summary.csv")
cat("\nRubin: gl =", round(mi$df, 1), "| varianza dentro =", signif(mi$within_variance, 4),
    "| entre =", signif(mi$between_variance, 4), "\n")

capture.output(sessionInfo(), file = "results/check_variance_session.txt")
