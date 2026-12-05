# Exploratory NHIS estimates by survey year, in the primary complete-case domain.
# Run from the project root after recording the survey-year decision.
source("R/run_adjusted_analysis.R")

run_year_contrasts <- function() {
  years <- 2023:2025
  prepared <- prepare_nhis_design(years, include_outcome = TRUE)
  design <- prepared$domain_design
  domain <- design$variables
  covariates <- prepared$covariates
  required <- unique(c("SRVY_YR", "insurance", "no_evaluation", covariates))
  stopifnot(all(required %in% names(domain)), !anyNA(domain[required]),
            setequal(unique(domain$SRVY_YR), years),
            setequal(unique(domain$insurance), c("Insured", "Uninsured")))

  # A recoded survey year is constant within each year's model. Identify it
  # by checking that its levels map one-to-one to the raw survey year.
  is_year <- vapply(covariates, function(variable) {
    cells <- table(domain[[variable]], domain$SRVY_YR)
    cells <- cells[rowSums(cells) > 0, , drop = FALSE]
    nrow(cells) == length(years) &&
      all(rowSums(cells > 0) == 1) && all(colSums(cells > 0) == 1)
  }, logical(1))
  if (sum(is_year) != 1L) stop("Could not uniquely identify the primary model's year covariate.")
  formula <- reformulate(c("insurance", covariates[!is_year]), "no_evaluation")
  predictors <- delete.response(terms(formula))

  by_year <- lapply(years, function(year) {
    index <- which(domain$SRVY_YR == year)
    data <- droplevels(domain[index, , drop = FALSE])
    target <- which(data$insurance == "Uninsured")
    standard <- data[target, , drop = FALSE]
    x <- model.matrix(predictors, data)
    x_uninsured <- model.matrix(predictors, standard)
    standard$insurance[] <- "Insured"
    x_insured <- model.matrix(predictors, standard)
    stopifnot(identical(colnames(x), colnames(x_uninsured)),
              identical(colnames(x), colnames(x_insured)))
    list(index = index, x = x, x_uninsured = x_uninsured, x_insured = x_insured,
         target = target, uninsured = data$insurance == "Uninsured",
         y = data$no_evaluation)
  })

  crude <- function(w, y, uninsured) {
    if (sum(w[uninsured]) <= 0 || sum(w[!uninsured]) <= 0) {
      stop("One insurance group has no positive weight.")
    }
    weighted.mean(y[uninsured], w[uninsured]) -
      weighted.mean(y[!uninsured], w[!uninsured])
  }

  adjusted <- function(w, group) {
    positive <- w > 0
    x <- group$x[positive, , drop = FALSE]
    y <- group$y[positive]
    if (length(unique(y)) < 2L || length(unique(group$uninsured[positive])) < 2L) {
      stop("Both response values and both insurance groups require positive weight.")
    }
    patterns <- unique(cbind(x, outcome = y))
    separation <- detectseparation::detect_separation(
      x = patterns[, seq_len(ncol(x)), drop = FALSE],
      y = patterns[, "outcome"], family = binomial()
    )
    if (!identical(separation$outcome, FALSE) || any(!is.finite(coef(separation)))) {
      stop("Separation detected or the separation check was inconclusive.")
    }
    fit <- glm.fit(x, y, weights = w[positive] / mean(w[positive]),
                   family = quasibinomial())
    if (!fit$converged || fit$rank < ncol(x) || any(!is.finite(fit$coefficients))) {
      stop("Model failed to converge or has unestimated coefficients.")
    }
    p_uninsured <- plogis(drop(group$x_uninsured %*% fit$coefficients))
    p_insured <- plogis(drop(group$x_insured %*% fit$coefficients))
    weighted.mean(p_uninsured - p_insured, w[group$target])
  }

  # Compute the annual estimates and between-year differences with the same
  # pooled JKn replicate weights, retaining covariance across cycles.
  pairs <- utils::combn(seq_along(years), 2)
  labels <- c(as.character(years),
              paste(years[pairs[2, ]], "minus", years[pairs[1, ]]))
  full_weights <- stats::weights(design, type = "sampling")
  replicate_weights <- stats::weights(design, type = "analysis")
  stopifnot(length(full_weights) == nrow(domain),
            nrow(replicate_weights) == nrow(domain),
            ncol(replicate_weights) == length(design$rscales))
  estimate_with_log <- function(method) {
    fit_number <- 0L
    issues <- list()
    callback <- function(w, data) {
      fit_number <<- fit_number + 1L
      annual <- vapply(seq_along(years), function(i) {
        group <- by_year[[i]]
        weights <- w[group$index]
        tryCatch({
          value <- withCallingHandlers(
            if (method == "crude") {
              crude(weights, group$y, group$uninsured)
            } else {
              adjusted(weights, group)
            },
            warning = function(condition) {
              issues[[length(issues) + 1L]] <<- data.frame(
                method = method, fit = fit_number - 1L, year = years[i],
                status = "warning", reason = conditionMessage(condition)
              )
              invokeRestart("muffleWarning")
            }
          )
          if (!is.finite(value)) stop("Non-finite estimate.")
          value
        }, error = function(condition) {
          issues[[length(issues) + 1L]] <<- data.frame(
            method = method, fit = fit_number - 1L, year = years[i],
            status = "failed", reason = conditionMessage(condition)
          )
          NA_real_
        })
      }, numeric(1))
      pooled <- if (method == "crude") {
        crude(w, data$no_evaluation, data$insurance == "Uninsured")
      } else numeric()
      100 * c(setNames(c(annual, annual[pairs[2, ]] - annual[pairs[1, ]]), labels),
              if (method == "crude") c(pooled_complete_case = pooled))
    }

    # Evaluate every JKn replicate. For each contrast, require all replicate
    # estimates to be finite before calculating its variance.
    point <- callback(full_weights, domain)
    replicate_values <- t(vapply(seq_len(ncol(replicate_weights)), function(j) {
      callback(replicate_weights[, j], domain)
    }, FUN.VALUE = point))
    output <- lapply(seq_along(point), function(i) {
      q <- replicate_values[, i]
      n_failed <- sum(!is.finite(q))
      if (i <= length(years)) {
        selected <- domain$SRVY_YR == years[i]
      } else if (i <= length(labels)) {
        selected <- domain$SRVY_YR %in% years[pairs[, i - length(years)]]
      } else selected <- rep(TRUE, nrow(domain))
      df <- survey::degf(subset(design, selected))
      se <- NA_real_
      if (is.finite(point[i]) && n_failed == 0L && df > 0) {
        center <- if (isTRUE(design$mse)) point[i] else mean(q[design$rscales > 0])
        se <- sqrt(design$scale * sum(design$rscales * (q - center)^2))
      }
      margin <- if (df > 0) qt(0.975, df) * se else NA_real_
      data.frame(method = method, contrast = names(point)[i],
                 estimate_pp = as.numeric(point[i]), se_pp = se,
                 lower_95_pp = point[i] - margin, upper_95_pp = point[i] + margin,
                 df = df, failed_replicates = n_failed,
                 status = if (is.finite(se)) "estimated" else "not_estimable")
    })
    list(results = do.call(rbind, output), issues = do.call(rbind, issues))
  }

  estimates <- lapply(c("crude", "adjusted"), estimate_with_log)
  results <- do.call(rbind, lapply(estimates, function(x) x$results))
  issues <- do.call(rbind, lapply(estimates, function(x) x$issues))
  if (is.null(issues)) {
    issues <- data.frame(method = character(), fit = integer(), year = integer(),
                         status = character(), reason = character())
  }
  sample <- do.call(rbind, Map(function(year, group) {
    data.frame(year = year, n_uninsured = sum(group$uninsured),
               n_insured = sum(!group$uninsured))
  }, years, by_year))
  output_dir <- file.path("results", "10_year_contrasts")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  write.csv(results, file.path(output_dir, "year_contrasts.csv"), row.names = FALSE)
  write.csv(sample, file.path(output_dir, "sample_by_year.csv"), row.names = FALSE)
  write.csv(issues, file.path(output_dir, "fit_issues.csv"), row.names = FALSE)
  print(sample, row.names = FALSE)
  print(results, row.names = FALSE)
  message("Finished. CSVs are in ", output_dir)
  invisible(results)
}

run_year_contrasts()
