raw <- file.path(tempdir(), "endes")
make_synthetic_endes(raw)
rounds <- lapply(YEARS, function(y) read_round(raw_files(y, raw), y, "not verified"))
births <- derive_variables(rounds, recompute_wealth_2012(raw_files(2012, raw))$score)
flow <- selection_flow(births)
analytic <- build_analytic(births, flow)
sets <- subset_analyses(analytic, 12)
A <- sets[[1]]; d <- A$d

test_that("the selection flow decreases and ends in the analytic sample", {
  n <- flow %>% filter(year == "Total") %>% arrange(version, step_no)
  expect_true(all(tapply(n$n, n$version, function(x) all(diff(x) <= 0))))
  expect_equal(nrow(d), n$n[n$version == "window 12" & n$step_no == 11])
  expect_true(all(d$age_m <= 12)); expect_true(all(d$tto %in% 0:1))
})

test_that("the mother tongue codes change in 2017", {
  expect_equal(mother_tongue(c(2016, 2017, 2016, 2017, 2024, 2011), c(1, 1, 2, 10, 12, 5)),
               c("Spanish", "Quechua", "Quechua", "Spanish", "Foreign", "Foreign"))
})

test_that("truncated wealth scores of 2012 rank below the published ones", {
  x <- births %>% filter(year == 2012)
  expect_gt(sum(x$wealth_trunc), 0)
  expect_lt(max(x$wealth_rank[x$wealth_trunc]), min(x$wealth_rank[!x$wealth_trunc]))
})

test_that("person-months follow the stated rule", {
  x <- tibble(tto = 0, dead = c(0, 0, 1, 1, 1), age_m = c(0, 5, 8, 3, 30), age_death_m = c(NA, NA, 0, 3, 20))
  B <- build_analysis(x)
  expect_equal(B$n_months, c(0, 5, 1, 4, 12))           # alive at 0; alive at 5; died in months 0, 3 and 20
  expect_equal(as.vector(tapply(B$pm$y, factor(B$pm$id, 1:5), sum, default = 0)), c(0, 0, 1, 1, 0))
  expect_equal(B$pm$t[B$pm$y == 1], c(0, 3))
})

test_that("the aggregated hazard model equals the person-month model", {
  expect_lt(check_aggregation(A, fit_once(A, d$wt_v005))$value, 1e-6)
})

test_that("cumulative risks are one minus the product of the survival probabilities", {
  b <- fit_hazard(A, d$wt_v005[A$pm$id])$coefficients
  r <- risk_delta(b, no_variance(b), zfun, K)
  h <- as.vector(expit(pm_design(1, 0:11) %*% b))
  expect_equal(r$risk1, 1 - cumprod(1 - h)); expect_equal(r$logrr, log(r$risk1 / r$risk0)); expect_equal(r$rd, r$risk1 - r$risk0)
})

test_that("the M-estimation agrees with WeightIt and with numerical derivatives", {
  v <- validate_mestimation(d, n_sub = 800)$value
  expect_lt(v[1], 1e-6); expect_gt(v[2], 0.99); expect_lt(v[3], 1.01); expect_lt(v[4], 1e-4)
})

test_that("bootstrap batches give the replicates of one continuous draw", {
  one <- bootstrap_states(d, 6, SEED, chunk = 6); two <- bootstrap_states(d, 6, SEED, chunk = 3)
  expect_equal(length(two), 2)
  set.seed(SEED); a <- draw_replicates(d, 3); b <- draw_replicates(d, 3)
  w <- function(r) lapply(r, function(x) x$weight.scale)
  assign(".Random.seed", two[[2]]$state, globalenv())
  expect_equal(w(draw_replicates(d, 3)), w(b))
  e <- bootstrap_batch(two[[2]], sets[1]); expect_equal(sort(unique(e$rep)), 4:6)
  expect_equal(e, bootstrap_batch(two[[2]], sets[1]))
  expect_equal(one[[1]]$state, two[[1]]$state)
})

test_that("saved replicates are read back, and refused for other data", {
  dir <- file.path(tempdir(), "rep"); b <- bootstrap_batch(bootstrap_states(d, 2, SEED)[[1]], sets[1])
  f <- save_replicates(b, 12, 2, SEED, d, dir)
  expect_equal(read_replicates(f, 12, 2, SEED, d)$logrr, b$logrr, tolerance = 1e-10)
  expect_error(read_replicates(f, 12, 2, SEED, d[-1, ]), "other data")
  expect_error(read_replicates(f, 12, 3, SEED, d), "B =")
})

test_that("the bias-corrected limits equal the percentile limits without bias", {
  x <- -500:500; ci <- boot_ci(x, 0)
  expect_equal(unname(ci["z0"]), 0); expect_equal(unname(ci["bc_lo"]), unname(ci["pct_lo"]))
  expect_lt(boot_ci(x, 100)["pct_hi"], boot_ci(x, 100)["bc_hi"])
})

test_that("files that differ from the inventory are refused", {
  inv <- read_csv(INVENTORY, show_col_types = FALSE)
  expect_equal(nrow(inv), 6 * length(YEARS) + 1); expect_false(anyNA(inv$sav_sha256)); expect_false(anyNA(inv$zip_sha256))
  expect_error(verify_files(raw_files(2010, raw), 2010, inv), "differs")
})
