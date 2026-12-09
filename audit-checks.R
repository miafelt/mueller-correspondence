# Supplementary reproducibility checks for MuellerCorrespondence-final.qmd.
# Run after sourcing analysis.R. Requires lpSolve (install.packages("lpSolve")).
# This file prints diagnostics and manuscript calculations without altering the fitted models or figures.
stopifnot(requireNamespace("lpSolve", quietly = TRUE))

separation_check <- function(model) {
  X <- model.matrix(model)
  y <- model.response(model.frame(model))
  Z <- X * (2 * y - 1)
  # Represent unrestricted coefficients as b_plus - b_minus, both nonnegative.
  A <- cbind(Z, -Z)
  n <- nrow(A)
  # Strict separation: positive signed margins, scaled to at least one.
  strict <- lpSolve::lp("min", rep(0, ncol(A)), A,
                        rep(">=", n), rep(1, n))
  # Weak separation: all margins nonnegative, at least one strictly positive.
  weak <- lpSolve::lp("min", rep(0, ncol(A)), rbind(A, colSums(A)),
                      rep(">=", n + 1L), c(rep(0, n), 1))
  stopifnot(strict$status %in% c(0L, 2L), weak$status %in% c(0L, 2L))
  data.frame(n = n, parameters = ncol(X), rank = qr(X)$rank,
             complete = strict$status == 0L,
             weak = weak$status == 0L,
             quasi_complete = strict$status == 2L && weak$status == 0L)
}
separation_results <- do.call(rbind, lapply(models, separation_check))
stopifnot(all(separation_results$quasi_complete),
          all(separation_results$rank == separation_results$parameters))
print(separation_results)

ame_parts <- function(model) {
  beta <- unname(coef(model)["word2vec_1_all_para_normalized"])
  p <- fitted(model)
  weight <- mean(p * (1 - p))
  data.frame(coefficient = beta, derivative_factor = weight, AME = beta * weight)
}
make_parts <- function(fits, estimator) {
  do.call(rbind, lapply(seq_along(fits), function(i) {
    data.frame(specification = names(fits)[i], estimator = estimator,
               ame_parts(fits[[i]]))
  }))
}
ame_decomposition <- rbind(make_parts(models, "Original glm output"),
                           make_parts(models_br, "Bias-reduced"))
print(ame_decomposition)

# Verify that the OLS contrasts obey the identities used in Section 4.4.
tau <- setNames(experimental_extension$estimate, experimental_extension$outcome)
stopifnot(isTRUE(all.equal(unname(tau["fund"]),
                          unname(tau["fund_one_percent"] + tau["fund_more_than_one"]))),
          isTRUE(all.equal(unname(tau["endorse"] - tau["fund"]),
                          unname(tau["support_no_funding"]))))
print(experimental_extension)

# Additional manuscript calculations from the existing fitted models and data.
# The original logistic fits are finite numerical outputs under separation.

cat("\nObservational sample and descriptive counts\n")
print(table(crossnat$country, crossnat$concession_delivered))
print(table(crossnat$size_factor, crossnat$concession_delivered))
print(table(crossnat$concession_promised, crossnat$concession_delivered))
print(crossnat[is.na(crossnat$intattention),
               c("protestnum", "description", "country", "year")])
cat("Share securing concessions:", mean(crossnat$concession_delivered), "\n")

cat("\nOriginal observational AMEs and intervals\n")
print(as.data.frame(figure1_data)[, c("specification", "n", "AME", "SE", "lower", "upper")])

cat("\nBias-reduced AMEs, no-promise AMEs, and relative changes\n")
labels <- names(models)
orig <- as.data.frame(figure1_data)[match(labels, as.character(figure1_data$specification)), ]
br <- as.data.frame(figure1_br_data)[match(labels, as.character(figure1_br_data$specification)), ]
no_promise <- as.data.frame(figure1_no_promise_data)[match(labels, as.character(figure1_no_promise_data$specification)), ]
stopifnot(identical(as.character(orig$specification), labels),
          identical(as.character(br$specification), labels),
          identical(as.character(no_promise$specification), labels),
          all(promise_same_rows))
ame_comparison <- data.frame(
  specification = labels,
  n = orig$n,
  original_AME = orig$AME,
  bias_reduced_AME = br$AME,
  bias_reduced_low = br$lower,
  bias_reduced_high = br$upper,
  without_promise_AME = no_promise$AME,
  without_promise_low = no_promise$lower,
  without_promise_high = no_promise$upper,
  reduction_percent = 100 * (1 - no_promise$AME / br$AME)
)
print(ame_comparison, row.names = FALSE)
cat("Maximum absolute AME change under bias reduction:",
    max(abs(orig$AME - br$AME)), "\n")
cat("Full model coefficient reduction (%):",
    100 * (1 - unname(coef(models_br[[6]])["word2vec_1_all_para_normalized"]) /
      unname(coef(models[[6]])["word2vec_1_all_para_normalized"])), "\n")
cat("Full model derivative-factor increase (%):",
    100 * (mean(fitted(models_br[[6]]) * (1 - fitted(models_br[[6]]))) /
      mean(fitted(models[[6]]) * (1 - fitted(models[[6]]))) - 1), "\n")
cat("Full model original local 0.1-unit AME approximation (percentage points):",
    100 * 0.1 * orig$AME[6], "\n")
print(coef(summary(models[[1]]))[grep("Sweden", rownames(coef(summary(models[[1]])))), , drop = FALSE])

cat("\nOriginal adjusted experimental coefficients and intervals\n")
print(as.data.frame(figure4_data)[, c("outcome", "estimate", "std.error", "lower", "upper", "p.value")])
cat("Funding odds ratio:", exp(unname(coef(exp_model2)["cohesion"])), "\n")

cat("\nReferendum responses, including missing outcomes\n")
print(with(sadata, table(cohesion, support, useNA = "ifany")))
print(with(sadata, table(cohesion, is.na(support), useNA = "ifany")))
print(as.data.frame(response_distribution)[, c("treatment", "response", "n", "proportion")])
cat("\nExperimental treatment contrasts, intervals, and Holm-adjusted p-values\n")
print(as.data.frame(experimental_extension), row.names = FALSE)
cat("Funding minus endorsement (percentage points):",
    100 * unname(tau["fund"] - tau["endorse"]), "\n")
cat("Share of funding contrast attributable algebraically to exactly 1% (%):",
    100 * unname(tau["fund_one_percent"] / tau["fund"]), "\n")
