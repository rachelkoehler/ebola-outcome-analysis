# metrics.R tests - CFR math does what it should
# run w/ devtools::test()

# these need the repo's data/raw folder, which isn't there during R CMD check
skip_if_not(has_project_data(), "repo data not available")

test_that("Wilson interval matches a known value and stays in [0, 1]", {
  ci <- wilson_ci(50, 100)
  expect_equal(round(ci$lower, 4), 0.4038)
  expect_equal(round(ci$upper, 4), 0.5962)
  edge <- wilson_ci(c(0, 10), c(10, 10))
  expect_true(all(edge$lower >= 0 & edge$upper <= 1))
})

test_that("CFR bounds bracket crude and resolved CFR", {
  m <- compute_outcome_metrics(read_who_snapshots())
  m <- m[!is.na(m$recoveries), ]
  expect_true(all(m$cfr_lower_bound <= m$crude_cfr + 1e-12))
  expect_true(all(m$resolved_cfr <= m$cfr_upper_bound + 1e-12))
  expect_true(all(m$crude_cfr <= m$resolved_cfr))
})

test_that("lag 0 equals crude CFR and longer lags raise CFR while cases grow", {
  s <- read_who_snapshots()
  l <- lagged_cfr(s, c(0, 14))
  l0 <- l[l$lag_days == 0, ]
  expect_equal(l0$lagged_cfr, s$confirmed_deaths / s$confirmed_cases)
  l14 <- l[l$lag_days == 14, ]
  expect_true(all(l14$lagged_cfr >= l0$lagged_cfr))
})

test_that("sensitivity analysis hits both bounds", {
  sens <- cfr_sensitivity(40, 40, 100, p_death = c(0, 1))
  expect_equal(sens$cfr, c(0.4, 0.6))
  expect_error(cfr_sensitivity(1, 1, 3, p_death = 2))
})
