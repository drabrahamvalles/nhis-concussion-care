# Paso 20 (POST HOC): tamizajes indeterminados por seguro y año.
# No usa el desenlace (TBIEVAL_A). Solo describe quién quedó indeterminado.

filas <- list()
for (y in 2023:2025) {
  # 1. Leer el archivo del año y quedarse con los Sample Adults
  x <- read.csv(sprintf("data/adult%02d.csv", y %% 100), na.strings = c("", "NA"))
  x <- x[x$HHSTAT_A %in% 1, ]
  
  # 2. Clasificar el tamizaje igual que en R/prepare_nhis_design.R
  si <- x$TBILCDCMG_A %in% 1 | x$TBIHLSBMC_A %in% 1   # algún "sí"
  no <- x$TBILCDCMG_A %in% 2 & x$TBIHLSBMC_A %in% 2   # "no" en ambas
  x$indet <- !si & !no                                # ni sí ni doble no
  
  # 3. Grupo de seguro (NOTCOV_A: 1 sin seguro, 2 con seguro)
  x$seguro <- ifelse(x$NOTCOV_A %in% 1, "Uninsured",
                     ifelse(x$NOTCOV_A %in% 2, "Insured", "Unknown"))
  x$year <- y
  filas[[length(filas) + 1]] <- x[, c("year", "seguro", "indet", "WTFA_A")]
}
d <- do.call(rbind, filas)

# 4. Resumir: n, indeterminados, % sin ponderar y % ponderado
resumir <- function(g, etiqueta_year) data.frame(
  year = etiqueta_year, insurance = g$seguro[1],
  n_adults = nrow(g), n_indeterminate = sum(g$indet),
  pct_unweighted = 100 * mean(g$indet),
  pct_weighted = 100 * sum(g$WTFA_A * g$indet) / sum(g$WTFA_A))

por_year <- do.call(rbind, lapply(split(d, list(d$year, d$seguro)),
                                  function(g) resumir(g, as.character(g$year[1]))))
pooled <- do.call(rbind, lapply(split(d, d$seguro),
                                function(g) resumir(g, "2023-2025")))
tabla <- rbind(por_year, pooled)
tabla <- tabla[order(tabla$insurance, tabla$year), ]
rownames(tabla) <- NULL

print(tabla, digits = 4)
cat("Total indeterminados:", sum(d$indet), "(debe ser 2,323)\n")
write.csv(tabla, "results/indeterminate_by_insurance_year.csv", row.names = FALSE)