# POST HOC (registrado en el protocolo v2.2, sección 8e, antes de correrlo).
# Agrega al modelo principal el ingreso familiar imputado (10 imputaciones oficiales
# de NCHS, Adultinc) Y el empleo (EMPWRKLSW1_A). Combina con las reglas de Rubin.
# Mismo modelo, misma estandarización (a los sin seguro) y mismo jackknife que el principal.
# Se basa en 11_run_income_mi.R; los cambios están marcados con "NUEVO".
# Corre desde la carpeta principal del proyecto. Tarda unas 11 veces lo que el análisis
# principal (1 modelo base + 10 imputaciones, cada uno con 1,298 ajustes).
source("R/run_adjusted_analysis.R")

read_columns <- function(path, columns, character_columns = character()) {
  header <- names(read.csv(path, nrows = 0))
  missing <- setdiff(columns, header)
  if (length(missing)) stop(path, " lacks: ", paste(missing, collapse = ", "))
  types <- rep("NULL", length(header))
  types[header %in% columns] <- "numeric"
  types[header %in% character_columns] <- "character"
  read.csv(path, colClasses = types, na.strings = c("", "NA"))[columns]
}

person_key <- function(year, hhx) paste(year, trimws(as.character(hhx)), sep = ":")

# Igual que en 11_run_income_mi.R: lee HHX como texto.
# NUEVO: también pide la columna de empleo EMPWRKLSW1_A.
prepare_with_hhx <- function(years) {
  prepare <- prepare_nhis_design
  reader_env <- new.env(parent = environment(prepare))
  reader_env$read.csv <- function(file, ..., colClasses = NA) {
    if (is.character(colClasses) && length(colClasses) > 1L) {
      header <- names(utils::read.csv(file, nrows = 0))
      stopifnot(length(header) == length(colClasses), "HHX" %in% header)
      colClasses[match("HHX", header)] <- "character"
    }
    utils::read.csv(file, ..., colClasses = colClasses)
  }
  environment(prepare) <- reader_env
  prepare(years, include_outcome = TRUE, additional_columns = c("HHX", "EMPWRKLSW1_A"))
}

run_income_employment_mi <- function() {
  years <- 2023:2025
  implicates <- 1:10
  prepared <- prepare_with_hhx(years)
  design <- prepared$domain_design

  # NUEVO: empleo. 1 = trabajó, 2 = no trabajó; otros códigos o blancos se excluyen.
  d <- design$variables
  cat("Empleo (EMPWRKLSW1_A) en el dominio principal, por seguro:\n")
  print(table(EMPWRKLSW1_A = d$EMPWRKLSW1_A, seguro = d$insurance, useNA = "ifany"))
  design <- subset(design, EMPWRKLSW1_A %in% 1:2)
  design$variables$employed <- factor(design$variables$EMPWRKLSW1_A,
                                      levels = c(2, 1), labels = c("No", "Yes"))
  domain <- design$variables
  cat("Casos con empleo válido:", nrow(domain),
      "| sin seguro:", sum(domain$insurance == "Uninsured"), "\n")

  stopifnot(is.character(domain$HHX), !anyNA(domain[c("SRVY_YR", "HHX")]))
  keys <- person_key(domain$SRVY_YR, domain$HHX)
  stopifnot(!anyDuplicated(keys))

  # Igual que en 11_run_income_mi.R: une las 10 imputaciones de ingreso por año y HHX
  income <- do.call(rbind, lapply(years, function(year) {
    path <- file.path("data", sprintf("adultinc%02d.csv", year %% 100))
    fields <- c("HHX", "IMPNUM_A", "RATCAT_A")
    header <- names(utils::read.csv(path, nrows = 0))
    if ("SRVY_YR" %in% header) fields <- c("SRVY_YR", fields)
    rows <- read_columns(path, fields, "HHX")
    if (!"SRVY_YR" %in% fields) rows$SRVY_YR <- rep.int(year, nrow(rows))
    stopifnot(nrow(rows) > 0, !anyNA(rows[c("SRVY_YR", "HHX", "IMPNUM_A")]),
              all(rows$SRVY_YR == year), setequal(unique(rows$IMPNUM_A), implicates))
    rows$key <- person_key(rows$SRVY_YR, rows$HHX)
    rows
  }))

  income_categories <- vapply(implicates, function(m) {
    imp <- income[income$IMPNUM_A == m, , drop = FALSE]
    stopifnot(!anyDuplicated(imp$key))
    index <- match(keys, imp$key)
    if (anyNA(index)) stop("Analytic records without an Adultinc match in imputation ", m)
    codes <- imp$RATCAT_A[index]
    if (any(!(codes %in% 1:14))) stop("Invalid or missing RATCAT_A in imputation ", m)
    codes
  }, numeric(nrow(domain)))

  # Modelo base en los MISMOS casos (sin ingreso ni empleo), para comparar
  baseline <- fit_adjusted_design(design, prepared$covariates, "income_employment_mi_baseline")
  if (baseline$status != "estimated") stop("The baseline model failed. Review its fit log.")

  fits <- do.call(rbind, lapply(implicates, function(m) {
    message("Imputación de ingreso ", m, " de ", length(implicates))
    imputed_design <- design
    imputed_design$variables$income_ratio_group <- cut(
      income_categories[, m], breaks = c(0, 3, 7, 14),
      labels = c("Below 100%", "100% to below 200%", "200% or above")
    )
    # NUEVO: ingreso + empleo
    fit <- fit_adjusted_design(
      imputed_design, c(prepared$covariates, "income_ratio_group", "employed"),
      sprintf("income_employment_mi_imp%02d", m)
    )
    cbind(imputation = m, fit)
  }))
  write.csv(fits, "results/income_employment_mi_by_imputation.csv", row.names = FALSE)
  if (any(fits$status != "estimated")) {
    stop("At least one imputed model failed. Review income_employment_mi_by_imputation.csv.")
  }

  # Reglas de Rubin, igual que en 11_run_income_mi.R (gl de Barnard-Rubin)
  m <- nrow(fits)
  q_bar <- mean(fits$difference_pp)
  within <- mean(fits$standard_error_pp^2)
  between <- var(fits$difference_pp)
  total <- within + (1 + 1 / m) * between
  lambda <- (1 + 1 / m) * between / total
  complete_df <- baseline$domain_df
  old_df <- if (lambda == 0) Inf else (m - 1) / lambda^2
  observed_df <- ((complete_df + 1) / (complete_df + 3)) * complete_df * (1 - lambda)
  df <- 1 / (1 / old_df + 1 / observed_df)
  margin <- qt(0.975, df) * sqrt(total)

  result <- data.frame(
    analytic_records = baseline$analytic_records,
    n_uninsured = baseline$n_uninsured, n_insured = baseline$n_insured,
    imputations = m, failed_fits = sum(fits$failed_fits),
    baseline_difference_pp = baseline$difference_pp,
    baseline_ci_lower_pp = baseline$ci_lower_pp, baseline_ci_upper_pp = baseline$ci_upper_pp,
    difference_pp = q_bar, change_from_baseline_pp = q_bar - baseline$difference_pp,
    within_variance = within, between_variance = between,
    standard_error_pp = sqrt(total), df = df,
    lower_95_pp = q_bar - margin, upper_95_pp = q_bar + margin
  )
  write.csv(result, "results/income_employment_mi_summary.csv", row.names = FALSE)
  print(result, row.names = FALSE)
  capture.output(sessionInfo(), file = "results/income_employment_mi_session.txt")
  invisible(result)
}

run_income_employment_mi()
