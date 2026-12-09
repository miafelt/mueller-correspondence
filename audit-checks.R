# Optional reproducibility checks for MuellerCorrespondence-edited.qmd.
# Run after sourcing analysis.R. Requires lpSolve (install.packages("lpSolve")).
# This file is supplemental; it does not alter the fitted models or figures.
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
