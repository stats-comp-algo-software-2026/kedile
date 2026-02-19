test_that("Mathematical derived gradient matches numerical gradient for linear model.", {
  # data simulation
  simulated_data <- simulate_data(
    n_obs = 200,
    n_pred = 4,
    model = "linear",
    intercept = 3,
    seed = 140778,
    option = list(signal_to_noise = 0.1)
  )

  beta_test <- simulated_data$coef_true

  # mathematical derived gradient
  grad_true <- hiperglm:::.gradient(
    beta_test,
    simulated_data$design,
    simulated_data$outcome
  )

  # numerical gradient
  grad_numerical <- approx_grad(
    func = function(beta) {
      hiperglm:::.log_likelihood(beta, simulated_data$design, simulated_data$outcome)
    },
    x = beta_test
  )

  # compare the gradient using are_all_close
  expect_true(
    are_all_close(
      grad_true,
      grad_numerical,
      abs_tol = 1e-3,
      rel_tol = 1e-3
    )
  )
})

test_that("Mathematical derived gradient matches numerical gradient for logistic model.", {
  # data simulation
  simulated_data <- simulate_data(
    n_obs = 200,
    n_pred = 4,
    model = "logit",
    intercept = 3,
    seed = 140778
  )

  beta_test <- simulated_data$coef_true

  # mathematical derived gradient
  grad_true <- hiperglm:::.gradient_logit(
    beta_test,
    simulated_data$design,
    simulated_data$outcome
  )

  # numerical gradient
  grad_numerical <- approx_grad(
    func = function(beta) {
      hiperglm:::.log_likelihood_logit(beta, simulated_data$design, simulated_data$outcome)
    },
    x = beta_test
  )

  # compare the gradient using are_all_close
  expect_true(
    are_all_close(
      grad_true,
      grad_numerical,
      abs_tol = 1e-3,
      rel_tol = 1e-3
    )
  )
})
