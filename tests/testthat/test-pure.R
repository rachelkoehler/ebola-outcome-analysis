# pure function tests - no data needed, these always run (incl. R CMD check)

test_that("Wilson interval matches a known value and stays in [0, 1]", {
  ci <- wilson_ci(50, 100)
  expect_equal(round(ci$lower, 4), 0.4038)
  expect_equal(round(ci$upper, 4), 0.5962)
  edge <- wilson_ci(c(0, 10), c(10, 10))
  expect_true(all(edge$lower >= 0 & edge$upper <= 1))
})

test_that("CFR sensitivity hits crude at p = 0 and upper bound at p = 1", {
  sens <- cfr_sensitivity(40, 40, 100, p_death = c(0, 1))
  expect_equal(sens$cfr, c(0.4, 0.6))
  expect_error(cfr_sensitivity(1, 1, 3, p_death = 2))
})

test_that("Rubin's rules: identical imputations give back the single estimate", {
  p <- rubin_pool(rep(0.4, 5), rep(0.001, 5))
  expect_equal(p$estimate, 0.4)
  expect_equal(p$se, sqrt(0.001))
  expect_equal(p$df, Inf)
})

test_that("care CFR: 0% community deaths = plain resolved CFR", {
  expect_equal(care_cfr(60, 40, 0)$cfr_in_care, 0.6)
  cc <- care_cfr(6209, 3512, c(0.3, 0.6))
  expect_gt(cc$cfr_in_care[1], cc$cfr_in_care[2])
})

test_that("estimators recover a known answer on a hand-built cohort", {
  # 4 deaths, 4 recoveries, 2 censored early
  d <- tibble::tibble(time = c(2, 3, 4, 5, 20, 21, 22, 23, 1, 1), event = c(1, 1, 1, 1, 2, 2, 2, 2, 0, 0))
  expect_equal(est_crude(d)$estimate, 0.4)
  expect_equal(est_resolved(d)$estimate, 0.5)
  aj <- est_aalen_johansen(d, horizon = 60)
  expect_equal(aj$estimate, 0.5, tolerance = 1e-8) # censored at day 1, before anything happens
})

test_that("project_root errors helpfully outside the repo", {
  old <- setwd(tempdir()); on.exit(setwd(old))
  withr_opt <- options(bvdmortality.root = NULL); on.exit(options(withr_opt), add = TRUE)
  expect_error(project_root(), "Can't find the project root")
})
