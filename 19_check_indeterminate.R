# Paso 15: ¿los registros sin ningún ítem de síntomas son entrevistas cortadas?
resumen <- do.call(rbind, lapply(2023:2025, function(y) {
  x <- read.csv(sprintf("data/adult%02d.csv", y %% 100), na.strings = c("", "NA"))
  # sin respuesta en ninguna pregunta de síntomas: en blanco o 8 ("not ascertained")
  sin_dato <- function(v) is.na(v) | v == 8
  grupo <- ifelse(x$HHSTAT_A %in% 1 & sin_dato(x$TBILCDCMG_A) & sin_dato(x$TBIHLSBMC_A),
                  "Ningun item de sintomas", "Resto de adultos")
  pct_blancos <- 100 * rowMeans(is.na(x))          # % de variables en blanco por persona
  vars <- intersect(c("PHSTAT_A", "NOTCOV_A", "EMPWRKLSW1_A"), names(x))
  falta <- sapply(vars, function(v) tapply(is.na(x[[v]]) | x[[v]] %in% c(7, 8, 9), grupo, mean))
  data.frame(year = y, grupo = names(table(grupo)), n = as.vector(table(grupo)),
             mediana_pct_blancos = as.vector(tapply(pct_blancos, grupo, median)),
             100 * falta, row.names = NULL)
}))
print(resumen, digits = 3)
cat("Total sin ningun item:", sum(resumen$n[resumen$grupo == "Ningun item de sintomas"]), "\n")