# insp.R tests - french sitreps

# these need the repo's data/raw folder, which isn't there during R CMD check
skip_if_not(has_project_data(), "repo data not available")

i <- read_insp_sitreps()

test_that("INSP file loads, consecutive reports reconcile", {
  expect_equal(nrow(i), 9)
  rc <- insp_reconcile(i)
  expect_true(nrow(rc) >= 1)
  expect_true(all(rc$cases_ok & rc$deaths_ok & rc$recoveries_ok))
})

test_that("community + CTE deaths add up to the day's deaths", {
  d <- i[!is.na(i$deaths_24h), ]
  expect_equal(d$community_deaths_24h + d$cte_deaths_24h, d$deaths_24h)
})

test_that("care CFR math: 0% community = resolved CFR, more community = lower care CFR", {
  expect_equal(care_cfr(60, 40, 0)$cfr_in_care, 0.6)
  cc <- care_cfr(6209, 3512, c(0.3, 0.6))
  expect_gt(cc$cfr_in_care[1], cc$cfr_in_care[2])
})

test_that("sensitivity grid corners = crude CFR and upper bound", {
  m <- compute_outcome_metrics(read_who_snapshots())
  latest <- m[m$report_id == "DON632", ]
  g <- sensitivity_grid(latest)
  expect_equal(g$cfr[g$p_care == 0 & g$p_unacc == 0], latest$crude_cfr)
  expect_equal(g$cfr[g$p_care == 1 & g$p_unacc == 1], latest$cfr_upper_bound)
})
