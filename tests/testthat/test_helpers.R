#' Both absolute and relative errors are small
test_that("are_all_close function correctly returns TRUE when both absolute and relative error are small", {
  v <- c(1, 2)
  w <- c(1.001, 2.002)
  test_result <- are_all_close(v, w, abs_tol = 1e-2, rel_tol = 1e-2)
  expect_true(test_result)
})

#' The relative error is 9e-2, which exceeds 1e-2
test_that("are_all_close function correctly returns FALSE when relative error exceeds rel_tol", {
  v <- c(0.01, 0.02)
  w <- c(0.011, 0.022)
  test_result <- are_all_close(v, w, abs_tol = 1e-2, rel_tol = 1e-2)
  expect_false(test_result)
})

#' The absolute error is 0.1 and 0.2, which exceeds 1e-2
test_that("are_all_close function correctly returns FALSE when absolute error exceeds abs_tol", {
  v <- c(100, 200)
  w <- c(100.1, 200.2)
  test_result <- are_all_close(v, w, abs_tol = 1e-2, rel_tol = 1e-2)
  expect_false(test_result)
})