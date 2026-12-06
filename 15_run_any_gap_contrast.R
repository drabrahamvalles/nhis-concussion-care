# POST HOC (registrado en el protocolo v2.2, sección 8d, antes de correrlo).
# Contraste: cualquier tiempo sin cobertura en los 12 meses previos
#   (sin seguro en la entrevista, o asegurado con interrupción: HINOTYR_A = 1)
# frente a asegurado todo el año (asegurado con HINOTYR_A = 2).
# Mismo modelo, misma estandarización (al grupo con interrupción) y mismo jackknife que el principal.
source("R/run_adjusted_analysis.R")

# 1. El mismo dominio de casos completos del análisis principal, agregando HINOTYR_A
prepared <- prepare_nhis_design(2023:2025, include_outcome = TRUE,
                                additional_columns = "HINOTYR_A")
design <- prepared$domain_design
d <- design$variables

# 2. ¿Cuántos asegurados no tienen una respuesta válida sobre interrupciones? (se excluyen)
cat("Asegurados del dominio principal según HINOTYR_A (1 = hubo interrupción, 2 = no hubo):\n")
print(table(HINOTYR_A = d$HINOTYR_A[d$NOTCOV_A == 2], useNA = "ifany"))

# 3. Se quedan: todos los sin seguro + los asegurados con respuesta 1 o 2
keep <- d$NOTCOV_A == 1 | (d$NOTCOV_A == 2 & d$HINOTYR_A %in% 1:2)
design <- subset(design, keep)

# 4. Grupos nuevos con los nombres que espera la función:
#    "Uninsured" = cualquier interrupción; "Insured" = asegurado todo el año
v <- design$variables
gap <- v$NOTCOV_A == 1 | v$HINOTYR_A %in% 1
design$variables$insurance <- factor(ifelse(gap, "Uninsured", "Insured"),
                                     levels = c("Uninsured", "Insured"))

cat("Cualquier interrupción:", sum(gap),
    "= sin seguro en la entrevista:", sum(v$NOTCOV_A == 1),
    "+ asegurados con interrupción:", sum(v$NOTCOV_A == 2 & gap), "\n")
cat("Asegurados todo el año:", sum(!gap), "\n")

# 5. Exactamente la misma función del análisis principal
result <- fit_adjusted_design(design, prepared$covariates, "posthoc_any_gap")

# 6. Registro de versiones, como en tus otros scripts
capture.output(sessionInfo(), file = "results/posthoc_any_gap_session.txt")