
data(us_fiscal_lsuw)

set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
irf                 <- compute_impulse_responses(run_no1, horizon = 2)

set.seed(1)
suppressMessages(
  irf2              <- us_fiscal_lsuw |>
    specify_bsvar$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_impulse_responses(horizon = 2)
)


expect_error(
  compute_impulse_responses(run_no1),
  info = "compute_impulse_responses: specify horizon."
)

expect_identical(
  irf[3,3,3,3], irf2[3,3,3,3],
  info = "compute_impulse_responses: identical for normal and pipe workflow."
)


set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
irf                 <- compute_impulse_responses(run_no1, horizon = 2, standardise = TRUE)

set.seed(1)
suppressMessages(
  irf2              <- us_fiscal_lsuw |>
    specify_bsvar$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_impulse_responses(horizon = 2, standardise = TRUE)
)



expect_equal(
  irf[1,1,1,1], 1,
  info = "compute_impulse_responses: unit own shock at 0 horizon."
)

expect_error(
  compute_impulse_responses(run_no1),
  info = "compute_impulse_responses: specify horizon."
)

expect_identical(
  irf[3,3,3,3], irf2[3,3,3,3],
  info = "compute_impulse_responses: identical for normal and pipe workflow."
)


# for bsvar_t
set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_t$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
irf                 <- compute_impulse_responses(run_no1, horizon = 2, standardise = TRUE)

set.seed(1)
suppressMessages(
  irf2              <- us_fiscal_lsuw |>
    specify_bsvar_t$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_impulse_responses(horizon = 2, standardise = TRUE)
)



expect_equal(
  irf[1,1,1,1], 1,
  info = "compute_impulse_responses: unit own shock at 0 horizon."
)

expect_error(
  compute_impulse_responses(run_no1),
  info = "compute_impulse_responses: specify horizon."
)

expect_identical(
  irf[3,3,3,3], irf2[3,3,3,3],
  info = "compute_impulse_responses: identical for normal and pipe workflow."
)






# for bsvar_hmsh
set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_hmsh$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
irf                 <- compute_impulse_responses(run_no1, horizon = 2, standardise = TRUE)

set.seed(1)
suppressMessages(
  irf2              <- us_fiscal_lsuw |>
    specify_bsvar_hmsh$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_impulse_responses(horizon = 2, standardise = TRUE)
)

expect_equal(
  irf[1,1,1,1], 1,
  info = "compute_impulse_responses: unit own shock at 0 horizon."
)

expect_error(
  compute_impulse_responses(run_no1),
  info = "compute_impulse_responses: specify horizon."
)

expect_identical(
  irf[3,3,3,3], irf2[3,3,3,3],
  info = "compute_impulse_responses: identical for normal and pipe workflow."
)





# for bsvar_exh
set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar_exh$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
irf                 <- compute_impulse_responses(run_no1, horizon = 2, standardise = TRUE)

set.seed(1)
suppressMessages(
  irf2              <- us_fiscal_lsuw |>
    specify_bsvar_exh$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_impulse_responses(horizon = 2, standardise = TRUE)
)

expect_equal(
  irf[1,1,1,1], 1,
  info = "compute_impulse_responses: unit own shock at 0 horizon."
)

expect_error(
  compute_impulse_responses(run_no1),
  info = "compute_impulse_responses: specify horizon."
)

expect_identical(
  irf[3,3,3,3], irf2[3,3,3,3],
  info = "compute_impulse_responses: identical for normal and pipe workflow."
)




# cumulative impulse responses
############################################################
cumsum_irf          <- function(x) {
  out               <- aperm(apply(unclass(x), c(1, 2, 4), cumsum), c(2, 3, 1, 4))
  dimnames(out)     <- dimnames(x)
  out
}

models              <- list(
  bsvar      = specify_bsvar,
  bsvar_exh  = specify_bsvar_exh,
  bsvar_msh  = specify_bsvar_msh,
  bsvar_hmsh = specify_bsvar_hmsh,
  bsvar_mix  = specify_bsvar_mix,
  bsvar_sv   = specify_bsvar_sv,
  bsvar_t    = specify_bsvar_t
)

for (model in names(models)) {
  set.seed(1)
  suppressMessages(
    specification_no1 <- models[[model]]$new(us_fiscal_lsuw)
  )
  run_no1           <- estimate(specification_no1, 3, 1, show_progress = FALSE)
  irf               <- compute_impulse_responses(run_no1, horizon = 3)
  irf_false         <- compute_impulse_responses(run_no1, horizon = 3, cumulative = FALSE)
  cirf              <- compute_impulse_responses(run_no1, horizon = 3, cumulative = TRUE)
  
  expect_identical(
    irf, irf_false,
    info = paste0("compute_impulse_responses (", model, "): cumulative = FALSE is the default.")
  )
  expect_null(
    attr(irf, "cumulative"),
    info = paste0("compute_impulse_responses (", model, "): no cumulative attribute by default.")
  )
  expect_inherits(
    cirf, "PosteriorIR",
    info = paste0("compute_impulse_responses (", model, "): cumulative output is PosteriorIR.")
  )
  expect_true(
    attr(cirf, "cumulative"),
    info = paste0("compute_impulse_responses (", model, "): cumulative attribute set.")
  )
  expect_identical(
    dim(cirf), dim(irf),
    info = paste0("compute_impulse_responses (", model, "): cumulative dimensions.")
  )
  expect_identical(
    dimnames(cirf), dimnames(irf),
    info = paste0("compute_impulse_responses (", model, "): cumulative dimnames.")
  )
  expect_equal(
    unclass(cirf)[,,1,], unclass(irf)[,,1,],
    info = paste0("compute_impulse_responses (", model, "): cumulative equal at horizon 0.")
  )
  expect_equal(
    as.vector(cirf), as.vector(cumsum_irf(irf)),
    info = paste0("compute_impulse_responses (", model, "): cumulative sums of impulse responses.")
  )
}


# cumulative and standardised
set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar$new(us_fiscal_lsuw)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
irf                 <- compute_impulse_responses(run_no1, horizon = 4, standardise = TRUE)
cirf                <- compute_impulse_responses(run_no1, horizon = 4, standardise = TRUE, cumulative = TRUE)

expect_equal(
  as.vector(cirf), as.vector(cumsum_irf(irf)),
  info = "compute_impulse_responses: cumulative sums of standardised impulse responses."
)
expect_equal(
  cirf[1,1,1,], rep(1, 3), check.attributes = FALSE,
  info = "compute_impulse_responses: cumulative standardised unit own shock at 0 horizon."
)
expect_equal(
  cirf[2,1,5,], irf[2,1,1,] + irf[2,1,2,] + irf[2,1,3,] + irf[2,1,4,] + irf[2,1,5,],
  info = "compute_impulse_responses: cumulative response at the last horizon."
)

set.seed(1)
suppressMessages(
  cirf2             <- us_fiscal_lsuw |>
    specify_bsvar$new() |>
    estimate(S = 3, thin = 1, show_progress = FALSE) |>
    compute_impulse_responses(horizon = 4, standardise = TRUE, cumulative = TRUE)
)
expect_identical(
  cirf, cirf2,
  info = "compute_impulse_responses: cumulative identical for normal and pipe workflow."
)


# argument checks
expect_error(
  compute_impulse_responses(run_no1, horizon = 2, cumulative = NA),
  pattern = "cumulative",
  info = "compute_impulse_responses: cumulative must not be NA."
)
expect_error(
  compute_impulse_responses(run_no1, horizon = 2, cumulative = "yes"),
  pattern = "cumulative",
  info = "compute_impulse_responses: cumulative must be logical."
)
expect_error(
  compute_impulse_responses(run_no1, horizon = 2, cumulative = c(TRUE, FALSE)),
  pattern = "cumulative",
  info = "compute_impulse_responses: cumulative must be a single value."
)


# summary, print, and plot
cirf_summary        <- summary(cirf)
expect_equal(
  cirf_summary$shock1[[2]][, "mean"], apply(cirf[2,1,,], 1, mean),
  info = "summary.PosteriorIR: works with cumulative impulse responses."
)
expect_stdout(
  print(cirf),
  pattern = "cumulative impulse responses",
  info = "print.PosteriorIR: reports cumulative impulse responses."
)
expect_stdout(
  print(irf),
  pattern = "Posterior draws of impulse responses",
  info = "print.PosteriorIR: reports impulse responses."
)

expect_equal(
  plot(cirf)$labels$title, "Cumulative Impulse Responses",
  info = "plot.PosteriorIR: default title for cumulative impulse responses."
)
expect_equal(
  plot(irf)$labels$title, "Impulse Responses",
  info = "plot.PosteriorIR: default title for impulse responses."
)
expect_equal(
  plot(cirf, main = "My title")$labels$title, "My title",
  info = "plot.PosteriorIR: explicit title for cumulative impulse responses."
)


# native entry points keep their earlier interface
set.seed(1)
suppressMessages(
  specification_no1 <- specify_bsvar$new(us_fiscal_lsuw, p = 2)
)
run_no1             <- estimate(specification_no1, 3, 1, show_progress = FALSE)
B                   <- run_no1$posterior$B
A                   <- run_no1$posterior$A
irf                 <- compute_impulse_responses(run_no1, horizon = 3)
cirf                <- compute_impulse_responses(run_no1, horizon = 3, cumulative = TRUE)
ir_old              <- .Call(bsvars:::`_bsvars_bsvars_ir`, B, A, 3L, 2L, FALSE)
ir1_old             <- .Call(bsvars:::`_bsvars_bsvars_ir1`, B[,,1], A[,,1], 3L, 2L, FALSE)
ir_cum              <- .Call(bsvars:::`_bsvars_bsvars_ir_cumulative`, B, A, 3L, 2L, FALSE, TRUE)
ir1_cum             <- .Call(bsvars:::`_bsvars_bsvars_ir1_cumulative`, B[,,1], A[,,1], 3L, 2L, FALSE, TRUE)

expect_equal(
  ir_old[[2]], unclass(irf)[,,,2], check.attributes = FALSE,
  info = "bsvars_ir: five-argument entry point unchanged."
)
expect_equal(
  ir1_old, unclass(irf)[,,,1], check.attributes = FALSE,
  info = "bsvars_ir1: five-argument entry point unchanged."
)
expect_equal(
  ir_cum[[2]], unclass(cirf)[,,,2], check.attributes = FALSE,
  info = "bsvars_ir_cumulative: cumulative impulse responses."
)
expect_equal(
  ir1_cum, unclass(cirf)[,,,1], check.attributes = FALSE,
  info = "bsvars_ir1_cumulative: cumulative impulse responses."
)
