
data(us_fiscal_lsuw)

set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
hd                  <- compute_historical_decompositions(run_no1)

set.seed(1)
suppressMessages(
  hd2               <- us_fiscal_lsuw |>
    specify_bsvar$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_historical_decompositions()
)



expect_equal(
  length(dim(hd)), length(dim(hd2)),
  info = "compute_historical_decompositions: same output dimensions for normal and pipe workflow."
)

expect_identical(
  hd[3,3,3,3], hd2[3,3,3,3],
  info = "compute_historical_decompositions: identical for normal and pipe workflow."
)


# historical decompositions add up to the data net of the deterministic component
set.seed(1)
suppressMessages(
  post_hd             <- estimate(specify_bsvar$new(us_fiscal_lsuw, p = 2), S = 3, show_progress = FALSE)
)
hd_sum              <- compute_historical_decompositions(post_hd, show_progress = FALSE)
Y_hd                <- post_hd$last_draw$data_matrices$Y
X_hd                <- post_hd$last_draw$data_matrices$X
A_hd                <- post_hd$posterior$A[,,3]
N_hd                <- nrow(Y_hd)
K_hd                <- 2 * N_hd
det_hd              <- matrix(0, N_hd, ncol(Y_hd))
z_hd                <- X_hd[1:K_hd, 1]
for (t in 1:ncol(Y_hd)) {
  det_hd[, t]       <- A_hd[, 1:K_hd] %*% z_hd + A_hd[, K_hd + 1]
  z_hd              <- c(det_hd[, t], z_hd[1:N_hd])
}
expect_equal(
  unname(apply(hd_sum[,,, 3], c(1, 3), sum) + det_hd), unname(Y_hd), tolerance = 1e-8,
  info = "compute_historical_decompositions: shock contributions add up to the data net of the deterministic component."
)
