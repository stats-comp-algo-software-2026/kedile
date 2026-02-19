test_that("Newton matches bfgs for logit model", {
  n_obs <- 32; n_pred <- 4
  simulated_data <- simulate_data(n_obs, n_pred, model = 'logit', seed = 1918)
  design <- simulated_data$design; outcome <- simulated_data$outcome
  via_newton_out <- hiper_glm(design, outcome, model = 'logit', option = list(mle_optimizer = 'newton'))
  via_bfgs_out <- hiper_glm(
    design, outcome, model = 'logit', option = list(mle_optimizer = 'bfgs')
  )
  expect_true(are_all_close(
    coef(via_newton_out), coef(via_bfgs_out), abs_tol = 1e-2, rel_tol = 1e-2
  ))
})