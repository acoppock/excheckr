test_that("suffix removal cannot merge two outcomes", {
  d <- data.frame(Z = c(0, 0, 1), Y_x = c(0, 1, 2), Y_x_01 = c(1, 0, 1))
  expect_error(scale_by_control(d, "Z"), "Y_x_s")
  expect_error(scale_by_control(d[3:1], "Z"), "Y_x_s")
  out <- scale_by_control(d, "Z", strip_suffix = NULL)
  expect_equal(out$Y_x_s, d$Y_x * sqrt(2))
  expect_equal(out$Y_x_01_s, d$Y_x_01 * sqrt(2))
})
