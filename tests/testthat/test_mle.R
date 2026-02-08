#' test the mle results from pseudoinverse and BFGS
test_that("MLE results for pseudoinverse and BFGS are close", {
  # data simulation
  data <- simulate_data(
    n_obs = 200, 
    n_pred = 4, 
    model = "linear", 
    intercept = 3,
    seed = 140778,
    signal_to_noise = 0.1
  )
  
  # mle from pseudoinverse
  fit_pi <- hiper_glm(data$design, data$outcome, mle_optimizer = "pseudo_inverse")
  mle_pi <- coef(fit_pi)
  
  # mle from BFGS
  fit_bfgs <- hiper_glm(data$design, data$outcome, mle_optimizer = "bfgs")
  mle_bfgs <- coef(fit_bfgs)
  
  # compare the mle using are_all_close
  expect_true(
    are_all_close(
      mle_pi, 
      mle_bfgs,
      abs_tol = 1e-3,
      rel_tol = 1e-3
    )
  )
})