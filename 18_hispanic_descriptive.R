library(survey)
# Comparación descriptiva por origen hispano (Paso 14b).
# PREESPECIFICADA en el protocolo v2 ("La comparación hispana será descriptiva y se
# presentará solo si cumple criterios de fiabilidad. No se hará una prueba formal de
# interacción."), pero ejecutada el 6 de diciembre de 2026, después del análisis principal.
# Criterios: NCHS Data Presentation Standards for Proportions (Parker et al., 2017).
# Porcentajes ponderados SIN ajustar, en el mismo dominio de casos completos.
source("R/prepare_nhis_design.R")

prepared <- prepare_nhis_design(2023:2025, include_outcome = TRUE)
design <- prepared$domain_design

# --- 1. Porcentaje sin evaluación en cada celda (origen hispano x seguro) ----
celda <- function(h, s) {
  sub <- subset(design, hispanic == h & insurance == s)
  v <- sub$variables
  n <- nrow(v)
  # Intervalo de Korn-Graubard (Clopper-Pearson con tamaño de muestra efectivo)
  ci <- survey::svyciprop(~no_evaluation, sub, method = "beta", level = 0.95)
  p <- as.numeric(ci)
  lim <- as.numeric(attr(ci, "ci"))
  var_p <- as.numeric(vcov(survey::svymean(~no_evaluation, sub)))
  n_eff <- min(n, p * (1 - p) / var_p)                   # tamaño efectivo, tope en n
  gl <- length(unique(paste(v$PSTRAT, v$PPSU))) - length(unique(v$PSTRAT))  # UPM - estratos
  ancho <- 100 * (lim[2] - lim[1])                       # ancho absoluto, en puntos
  ancho_rel <- 100 * ancho / (100 * p)                   # ancho relativo, en %
  data.frame(
    hispanic = h, insurance = s, n = n, eventos = sum(v$no_evaluation),
    pct = 100 * p, ic_inf = 100 * lim[1], ic_sup = 100 * lim[2],
    n_efectivo = n_eff, gl = gl, ancho = ancho, ancho_relativo = ancho_rel,
    # Criterios NCHS: n y n efectivo >= 30; ancho < 30; si ancho > 5, relativo <= 130;
    # eventos > 0; gl >= 8
    fiable = n >= 30 & n_eff >= 30 & ancho < 30 &
      (ancho <= 5 | ancho_rel <= 130) & sum(v$no_evaluation) > 0 & gl >= 8
  )
}

celdas <- do.call(rbind, list(
  celda("Yes", "Uninsured"), celda("Yes", "Insured"),
  celda("No", "Uninsured"),  celda("No", "Insured")
))
print(celdas, digits = 3, row.names = FALSE)

# --- 2. Diferencia descriptiva (sin seguro menos con seguro) en cada grupo ----
# Sin ajustar y sin prueba de interacción, como dice el protocolo.
por_celda <- survey::svyby(~no_evaluation, ~hispanic + insurance, design,
                           survey::svymean, covmat = TRUE)
dif <- survey::svycontrast(por_celda, list(
  hispanic     = c("Yes.Uninsured" = 1, "Yes.Insured" = -1),
  non_hispanic = c("No.Uninsured" = 1,  "No.Insured" = -1)
))
gl_dominio <- survey::degf(design)
diferencias <- data.frame(
  grupo = names(coef(dif)),
  diferencia_pp = 100 * as.numeric(coef(dif)),
  ic_inf = 100 * (as.numeric(coef(dif)) - qt(0.975, gl_dominio) * as.numeric(SE(dif))),
  ic_sup = 100 * (as.numeric(coef(dif)) + qt(0.975, gl_dominio) * as.numeric(SE(dif)))
)
print(diferencias, digits = 3, row.names = FALSE)

dir.create("results", showWarnings = FALSE)
write.csv(celdas, "results/hispanic_descriptive_cells.csv", row.names = FALSE)
write.csv(diferencias, "results/hispanic_descriptive_differences.csv", row.names = FALSE)
capture.output(sessionInfo(), file = "results/hispanic_descriptive_session.txt")
cat("Finished. CSVs in results/\n")
