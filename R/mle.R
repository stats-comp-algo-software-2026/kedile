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

.log_likelihood_logit <- function(beta, design, outcome) {
  est <- as.vector(design %*% beta)
  log_likelihood <- sum(outcome * est - log(1 + exp(est)))

  return(log_likelihood)
}

.gradient <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  gradient <- t(design) %*% residuals / noise_var

  return(as.vector(gradient))
}

.gradient_logit <- function(beta, design, outcome) {
  est <- as.vector(design %*% beta)
  pi <- exp(est) / (1 + exp(est))
  gradient <- t(design) %*% (outcome - pi)

  return(as.vector(gradient))
}

.hessian_logit <- function(beta, design) {
  est <- as.vector(design %*% beta)
  pi <- exp(est) / (1 + exp(est))
  W <- diag(pi * (1 - pi))
  hessian <- -t(design) %*% W %*% design

  return(hessian)
}

.bfgs <- function(design, outcome, model) {

  model_list <- c("linear", "logit")
  if (!model %in% model_list) {
    stop(sprintf(
      "Unsupported model type '%s'. Must be one of: %s.",
      model, paste(model_list, collapse = ", ")
    ))
  }

  p <- ncol(design)
  n <- length(outcome)

  beta_0 <- rep(0, p)

  if (model == "linear") {
    fn <- .log_likelihood
    gr <- .gradient
  } else if (model == "logit") {
    fn <- .log_likelihood_logit
    gr <- .gradient_logit
  }

  optim_result <- optim(
    par = beta_0,
    fn = fn,
    gr = gr,
    design = design,
    outcome = outcome,
    method = "BFGS",
    control = list(fnscale = -1, maxit = 1000)
  )

  if (optim_result$convergence != 0) {
    warning(sprintf(
      "BFGS optimization did not converge (code %d).",
      optim_result$convergence
    ))
  }

  coefficients <- optim_result$par

  list(
    coefficients = as.vector(coefficients)
  )
}

.newton <- function(design, outcome, max_iter = 100, abs_tol = 1e-4, rel_tol = 1e-4) {
  beta <- rep(0, ncol(design))
  log_likelihood_old <- -Inf

  for (i in 1:max_iter) {
    gradient <- .gradient_logit(beta, design, outcome)
    hessian <- .hessian_logit(beta, design)
    beta <- beta - solve(hessian, gradient)
    log_likelihood_new <- .log_likelihood_logit(beta, design, outcome)

    abs_diff <- abs(log_likelihood_new - log_likelihood_old)
    abs_converge <- abs_diff < abs_tol
    rel_converge <- (abs_diff / abs(log_likelihood_new)) < rel_tol

    if (abs_converge && rel_converge) {
      break
    }

    if (i == max_iter) {
      warning(paste(
        "Newton's method did not converge."
      ))
    }

    log_likelihood_old <- log_likelihood_new
  }

  list(
    coefficients = as.vector(beta)
  )
}

