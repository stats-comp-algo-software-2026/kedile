#' model fitting using pseudo_inverse
#' 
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

#' calculate log likelihood
#'
.log_likelihood <- function(beta, design, outcome, noise_var = 1) {
  n <- length(outcome)
  residuals <- outcome - design %*% beta
  log_likelihood <- -(n/2) * log(2*pi*noise_var) - 0.5/noise_var * sum(residuals^2)
  
  return(log_likelihood)
}

#' calculate gradient
#'
.gradient <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  gradient <- t(design) %*% residuals / noise_var
  
  return(as.vector(gradient))
}

#' model fitting using bfgs
#'
.bfgs <- function(design, outcome) {
  p <- ncol(design)
  n <- length(outcome)
  
  beta_0 <- rep(0, p)
  
  # apply bfgs
  optim_result <- optim(
    par = beta_0,
    fn = .log_likelihood,
    gr = .gradient,
    design = design,
    outcome = outcome,
    method = "BFGS",
    control = list(fnscale = -1, maxit = 1000)
  )
  
  # retrieve the mle
  coefficients <- optim_result$par
  
  list(
    coefficients = as.vector(coefficients)
  )
}

#' numerical calculated gradient
#' 
.approx_grad <- function(func, x, dx = .Machine$double.eps^(1/3)) {
  numerical_grad <- rep(0, length(x))
  
  for (i in 1:length(x)) {
    e_i <- rep(0, length(x))
    e_i[i] <- dx
    numerical_grad[i] <- (func(x + e_i) - func(x - e_i)) / (2 * dx)
  }
  
  return(numerical_grad)
}