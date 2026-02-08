#' @export
hiper_glm <- function(design, outcome, mle_optimizer) {
  warning("The function is not completed yet.")

  # find the mle
  if (mle_optimizer == "pseudo_inverse") {
    mle_results <- .pseudo_inverse(design, outcome)
  } else if (mle_optimizer == "bfgs") {
    mle_results <- .bfgs(design, outcome)
  }

  hglm_out <- list(
    coefficients = mle_results$coefficients
  )
  class(hglm_out) <- "hiperglm"
  return(hglm_out)
}
