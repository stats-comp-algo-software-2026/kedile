#' Fit high-performance generalized linear model
#'
#' @param design A numeric matrix of predictors.
#' @param outcome A numeric vector of response.
#' @param mle_optimizer A string specifying the optimization method ("pseudo_inverse" or "bfgs").
#' @return An object containing the output of the fitted GLM.
#' @export
hiper_glm <- function(design, outcome, mle_optimizer) {
  warning("The function is not completed yet.")

  optimizer_list <- c("pseudo_inverse", "bfgs")
  if (!mle_optimizer %in% supported_optimizers) {
    stop(sprintf(
      "Unsupported optimizer '%s'. Must be one of: %s.",
      mle_optimizer, paste(optimizer_list, collapse = ", ")
    ))
  }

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
