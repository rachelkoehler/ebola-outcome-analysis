# sim + estimator tests - reproducible, calibrated, estimators sane
# run w/ devtools::test()

# these need the repo's data/raw folder, which isn't there during R CMD check
skip_if_not(has_project_data(), "repo data not available")

s <- read_who_snapshots()

test_that("simulated cohort has the expected structure and is reproducible", {
  d1 <- simulate_cohort(500, snapshots = s, seed = 1)
  d2 <- simulate_cohort(500, snapshots = s, seed = 1)
  expect_identical(d1, d2)
  expect_equal(nrow(d1), 500)
  expect_true(all(d1$event %in% 0:2))
  expect_true(all(d1$time > 0))
  expect_true(all(d1$notif_date <= as.Date("2026-12-02")))
})

test_that("intercept calibration hits the target CFR", {
  d <- simulate_cohort(20000, snapshots = s, target_cfr = 0.3, seed = 2)
  # SD of the sample proportion is ~0.003 at n = 20000
  expect_lt(abs(mean(d$true_death) - 0.3), 0.015)
})

test_that("observed deaths are true deaths and no-loss cohorts have no lost patients", {
  d <- simulate_cohort(2000, snapshots = s, missing_mechanism = "none", seed = 3)
  expect_false(any(d$lost))
  expect_true(all(d$true_death[d$event == 1]))
  expect_false(any(d$true_death[d$event == 2]))
})

test_that("MNAR loses more survivors than deaths", {
  d <- simulate_cohort(10000, snapshots = s, missing_mechanism = "MNAR", p_lost = 0.3, seed = 4)
  expect_gt(mean(d$lost[!d$true_death]), mean(d$lost[d$true_death]))
})

test_that("Aalen-Johansen is close to truth with complete follow-up", {
  d <- simulate_cohort(4000, analysis_date = as.Date("2026-12-02"), snapshots = s,
                       missing_mechanism = "none", seed = 5)
  aj <- est_aalen_johansen(d)
  expect_equal(aj$estimate, mean(d$true_death), tolerance = 0.03)
  expect_lt(aj$lower, aj$estimate)
})

test_that("Rubin's rules reduce to the single estimate when imputations agree", {
  p <- rubin_pool(rep(0.4, 5), rep(0.001, 5))
  expect_equal(p$estimate, 0.4)
  expect_equal(p$se, sqrt(0.001))
})

test_that("estimate_all returns one row per estimator with sane intervals", {
  d <- simulate_cohort(800, snapshots = s, missing_mechanism = "MCAR", seed = 6)
  e <- estimate_all(d, m = 3)
  expect_equal(nrow(e), 4)
  expect_true(all(e$lower <= e$estimate & e$estimate <= e$upper))
  expect_true(all(e$estimate >= 0 & e$estimate <= 1))
})
