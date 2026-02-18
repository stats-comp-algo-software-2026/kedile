#' extract coefficients from hiperglm output.
#'
#' @param hglm_out An object containing the output of the fitted GLM
#' @return A numeric vector of estimated coefficients.
#' @export
coef.hiperglm <- function(hglm_out) {
  return(hglm_out$coefficients)
}

#' Extract the variance-covariance matrix from hiperglm output.
#'
#' @param hglm_out An object containing the output of the fitted GLM
#' @return A numeric matrix of the variance-covariance of the estimated coefficients.
#' @export
vcov.hiperglm <- function(hglm_out) {
  warning("The function is not completed yet.")
}

#' Print a hiperglm object
#'
#' @param hglm_out An object containing the output of the fitted GLM
#' @return A message showing that it is not masked by the original "print".
#' @export
print.hiperglm <- function(hglm_out) {
  cat("Output of hiperglm.\n")
}
