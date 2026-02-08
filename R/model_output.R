#' @export
coef.hiperglm <- function(hglm_out) {
  warning("The function is not completed yet.")
  return(hglm_out$coefficients)
}

#' @export
vcov.hiperglm <- function(hglm_out) {
  warning("The function is not completed yet.")
}

#' @export
print.hiperglm <- function(hglm_out) {
  cat("Output of hiperglm.\n")
}
