
data(us_fiscal_lsuw)

set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
fevd                <- compute_variance_decompositions(run_no1, horizon = 2)

set.seed(1)
suppressMessages(
  fevd2               <- us_fiscal_lsuw |>
    specify_bsvar$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_variance_decompositions(horizon = 2)
)

expect_error(
  compute_variance_decompositions(run_no1),
  info = "compute_variance_decompositions: specify horizon."
)

expect_equal(
  sum(fevd[1,,1,1]), 100,
  info = "compute_variance_decompositions: sum to 100%."
)

expect_identical(
  fevd[3,3,3,3], fevd2[3,3,3,3],
  info = "compute_variance_decompositions: identical for normal and pipe workflow."
)





set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_mix$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
fevd                <- compute_variance_decompositions(run_no1, horizon = 2)

suppressMessages({
  set.seed(1)
  fevd2               <- us_fiscal_lsuw |>
    specify_bsvar_mix$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_variance_decompositions(horizon = 2)
})

expect_error(
  compute_variance_decompositions(run_no1),
  info = "compute_variance_decompositions in an msh model: specify horizon."
)

expect_equal(
  sum(fevd[1,,1,1]), 100,
  info = "compute_variance_decompositions in an msh model: sum to 100%."
)





set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_msh$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
fevd                <- compute_variance_decompositions(run_no1, horizon = 2)

suppressMessages({
  set.seed(1)
  fevd2               <- us_fiscal_lsuw |>
    specify_bsvar_msh$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_variance_decompositions(horizon = 2)
})

expect_error(
  compute_variance_decompositions(run_no1),
  info = "compute_variance_decompositions in an msh model: specify horizon."
)

expect_equal(
  sum(fevd[1,,1,1]), 100,
  info = "compute_variance_decompositions in an msh model: sum to 100%."
)






set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_sv$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
fevd                <- compute_variance_decompositions(run_no1, horizon = 2)

suppressMessages({
  set.seed(1)
  fevd2               <- us_fiscal_lsuw |>
    specify_bsvar_sv$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_variance_decompositions(horizon = 2)
})

expect_error(
  compute_variance_decompositions(run_no1),
  info = "compute_variance_decompositions in a sv model: specify horizon."
)

expect_equal(
  sum(fevd[1,,1,1]), 100,
  info = "compute_variance_decompositions in a sv model: sum to 100%."
)




# t
set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_t$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
fevd                <- compute_variance_decompositions(run_no1, horizon = 2)

suppressMessages({
  set.seed(1)
  fevd2               <- us_fiscal_lsuw |>
    specify_bsvar_t$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_variance_decompositions(horizon = 2)
})

expect_error(
  compute_variance_decompositions(run_no1),
  info = "compute_variance_decompositions in a sv model: specify horizon."
)

expect_equal(
  sum(fevd[1,,1,1]), 100,
  info = "compute_variance_decompositions in a sv model: sum to 100%."
)




# hmsh
set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_hmsh$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
fevd                <- compute_variance_decompositions(run_no1, horizon = 2)

suppressMessages({
  set.seed(1)
  fevd2               <- us_fiscal_lsuw |>
    specify_bsvar_hmsh$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_variance_decompositions(horizon = 2)
})

expect_error(
  compute_variance_decompositions(run_no1),
  info = "compute_variance_decompositions in a hmsh model: specify horizon."
)

expect_equal(
  sum(fevd[1,,1,1]), 100,
  info = "compute_variance_decompositions in a hmsh model: sum to 100%."
)





# exh
set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_exh$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
fevd                <- compute_variance_decompositions(run_no1, horizon = 2)

suppressMessages({
  set.seed(1)
  fevd2               <- us_fiscal_lsuw |>
    specify_bsvar_exh$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_variance_decompositions(horizon = 2)
})

expect_error(
  compute_variance_decompositions(run_no1),
  info = "compute_variance_decompositions in a hmsh model: specify horizon."
)

expect_equal(
  sum(fevd[1,,1,1]), 100,
  info = "compute_variance_decompositions in a hmsh model: sum to 100%."
)


# variance decompositions match the forecast error variance computed from the impulse responses
set.seed(1)
suppressMessages(
  post_fevd           <- estimate(specify_bsvar$new(us_fiscal_lsuw, p = 2), S = 3, show_progress = FALSE)
)
fevd_h              <- compute_variance_decompositions(post_fevd, horizon = 4)
irf_h               <- compute_impulse_responses(post_fevd, horizon = 4)
contrib_h           <- apply(irf_h[,,, 2]^2, 1:2, sum)
expect_equal(
  unname(fevd_h[,, 5, 2]), unname(100 * contrib_h / rowSums(contrib_h)), tolerance = 1e-8,
  info = "compute_variance_decompositions: shares of the forecast error variance implied by the impulse responses."
)
