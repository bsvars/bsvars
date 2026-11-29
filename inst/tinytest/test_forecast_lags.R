# Regression test: multi-step forecast lag shifting for VAR(p >= 2), with and without exogenous variables

set.seed(123)
spec_p3 = specify_bsvar$new(us_fiscal_lsuw, p = 3)
post_p3 = estimate(spec_p3, S = 3, show_progress = FALSE)
fore_p3 = forecast(post_p3, horizon = 4)

Y = post_p3$last_draw$data_matrices$Y
T_obs = ncol(Y)

for (s in seq_len(dim(post_p3$posterior$A)[3])) {
  A = post_p3$posterior$A[, , s]
  X1 = c(Y[, T_obs], Y[, T_obs - 1], Y[, T_obs - 2], 1)
  X2 = c(fore_p3$forecasts[, 1, s], Y[, T_obs], Y[, T_obs - 1], 1)
  X3 = c(fore_p3$forecasts[, 2, s], fore_p3$forecasts[, 1, s], Y[, T_obs], 1)
  X4 = c(fore_p3$forecasts[, 3, s], fore_p3$forecasts[, 2, s], fore_p3$forecasts[, 1, s], 1)

  expect_equal(fore_p3$forecast_mean[, 1, s], as.vector(A %*% X1), tolerance = 1e-10)
  expect_equal(fore_p3$forecast_mean[, 2, s], as.vector(A %*% X2), tolerance = 1e-10)
  expect_equal(fore_p3$forecast_mean[, 3, s], as.vector(A %*% X3), tolerance = 1e-10)
  expect_equal(fore_p3$forecast_mean[, 4, s], as.vector(A %*% X4), tolerance = 1e-10)
}

# Same check with exogenous variables (p = 2, d = 1)
set.seed(456)
exog = matrix(seq_len(nrow(us_fiscal_lsuw)) / 100, ncol = 1)
exog_fc = matrix(c(2.5, 3.5, 4.5), ncol = 1)
spec_ex = specify_bsvar$new(us_fiscal_lsuw, p = 2, exogenous = exog)
post_ex = estimate(spec_ex, S = 3, show_progress = FALSE)
fore_ex = suppressMessages(forecast(post_ex, horizon = 3, exogenous_forecast = exog_fc))

Y_ex = post_ex$last_draw$data_matrices$Y
T_ex = ncol(Y_ex)

for (s in seq_len(dim(post_ex$posterior$A)[3])) {
  A = post_ex$posterior$A[, , s]
  X1 = c(Y_ex[, T_ex], Y_ex[, T_ex - 1], 1, exog_fc[1, ])
  X2 = c(fore_ex$forecasts[, 1, s], Y_ex[, T_ex], 1, exog_fc[2, ])
  X3 = c(fore_ex$forecasts[, 2, s], fore_ex$forecasts[, 1, s], 1, exog_fc[3, ])

  expect_equal(fore_ex$forecast_mean[, 1, s], as.vector(A %*% X1), tolerance = 1e-10)
  expect_equal(fore_ex$forecast_mean[, 2, s], as.vector(A %*% X2), tolerance = 1e-10)
  expect_equal(fore_ex$forecast_mean[, 3, s], as.vector(A %*% X3), tolerance = 1e-10)
}

# Verify p = 1 case still works with and without exogenous variables
set.seed(789)
spec_p1 = specify_bsvar$new(us_fiscal_lsuw, p = 1)
post_p1 = estimate(spec_p1, S = 2, show_progress = FALSE)
fore_p1 = forecast(post_p1, horizon = 3)
Y_p1 = post_p1$last_draw$data_matrices$Y
T_p1 = ncol(Y_p1)
for (s in seq_len(dim(post_p1$posterior$A)[3])) {
  A = post_p1$posterior$A[, , s]
  expect_equal(fore_p1$forecast_mean[, 1, s], as.vector(A %*% c(Y_p1[, T_p1], 1)), tolerance = 1e-10)
  expect_equal(fore_p1$forecast_mean[, 2, s], as.vector(A %*% c(fore_p1$forecasts[, 1, s], 1)), tolerance = 1e-10)
  expect_equal(fore_p1$forecast_mean[, 3, s], as.vector(A %*% c(fore_p1$forecasts[, 2, s], 1)), tolerance = 1e-10)
}
