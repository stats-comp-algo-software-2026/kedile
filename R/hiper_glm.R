#' Fit high-performance generalized linear model
#'
#' @param design A numeric matrix of predictors.
#' @param outcome A numeric vector of response.
#' @param model A string specifying the model.
#' @param option An optional list containing strings for parameters like specifying the optimization method.
#' @return An object containing the output of the fitted GLM.
#' @export
hiper_glm <- function(design, outcome, model, option = list()) {
  warning("The function is not completed yet.")
  mle_optimizer <- option$mle_optimizer
  if (is.null(mle_optimizer)) mle_optimizer <- "newton"

  optimizer_list <- c("pseudo_inverse", "bfgs", "newton")
  if (!mle_optimizer %in% optimizer_list) {
    stop(sprintf(
      "Unsupported optimizer '%s'. Must be one of: %s.",
      mle_optimizer, paste(optimizer_list, collapse = ", ")
    ))
  }

  model_list <- c("linear", "logit")
  if (!model %in% model_list) {
    stop(sprintf(
      "Unsupported model type '%s'. Must be one of: %s.",
      model, paste(model_list, collapse = ", ")
    ))
  }

  if (model == "linear") {
    if (is.null(option$mle_optimizer)) mle_optimizer <- "pseudo_inverse"
    if (mle_optimizer == "pseudo_inverse") {
      mle_results <- .pseudo_inverse(design, outcome)
    } else if (mle_optimizer == "bfgs") {
      mle_results <- .bfgs(design, outcome, model = "linear")
    }
  } else if (model == "logit") {
    if (mle_optimizer == "bfgs") {
      mle_results <- .bfgs(design, outcome, model = "logit")
    } else {
      mle_results <- .newton(design, outcome)
    }
  }

  hglm_out <- list(
    coefficients = mle_results$coefficients
  )
  class(hglm_out) <- "hiperglm"
  return(hglm_out)
}
