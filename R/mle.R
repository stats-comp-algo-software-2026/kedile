.pseudo_inverse <- function(design, outcome) {
  svd_result <- svd(design)
  U <- svd_result$u
  D <- svd_result$d
  V <- svd_result$v

  Uty <- crossprod(U, outcome)
  coefficients <- V %*% (Uty / D)

  list(
    coefficients = as.vector(coefficients)
  )
}

.log_likelihood <- function(beta, design, outcome, noise_var = 1) {
  n <- length(outcome)
  residuals <- outcome - design %*% beta
  log_likelihood <- -(n / 2) * log(2 * pi * noise_var) - 0.5 / noise_var * sum(residuals^2)

  return(log_likelihood)
}

.gradient <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  gradient <- t(design) %*% residuals / noise_var

  return(as.vector(gradient))
}

.bfgs <- function(design, outcome) {
  p <- ncol(design)
  n <- length(outcome)

  beta_0 <- rep(0, p)

  optim_result <- optim(
    par = beta_0,
    fn = .log_likelihood,
    gr = .gradient,
    design = design,
    outcome = outcome,
    method = "BFGS",
    control = list(fnscale = -1, maxit = 1000)
  )

  if (optim_result$convergence != 0) {
    warning(sprintf(
      "BFGS optimization did not converge (code %d). Results may be unreliable.",
      optim_result$convergence
    ))
  }

  coefficients <- optim_result$par

  list(
    coefficients = as.vector(coefficients)
  )
}

