# subgroup tests - health workers + provinces

# these need the repo's data/raw folder, which isn't there during R CMD check
skip_if_not(has_project_data(), "repo data not available")

test_that("health-worker + province files load and make sense", {
  h <- read_who_health_workers()
  p <- read_who_provinces()
  expect_true(all(h$hcw_deaths <= h$hcw_cases, na.rm = TRUE))
  expect_true(all(p$confirmed_deaths <= p$confirmed_cases))
  # province totals can't be more than the national total from the same report
  s <- read_who_snapshots()
  tot <- dplyr::summarise(dplyr::group_by(p, report_id), cases = sum(confirmed_cases))
  nat <- s$confirmed_cases[match(tot$report_id, s$report_id)]
  expect_true(all(tot$cases <= nat))
})

test_that("hcw metrics: NA in, NA out (no fake zeros)", {
  h <- hcw_metrics(read_who_health_workers())
  expect_true(is.na(h$resolved_cfr[h$report_id == "DON612"])) # no recoveries reported
  expect_equal(round(h$crude_cfr[h$report_id == "DON615"], 3), round(45 / 155, 3))
})

test_that("province metrics match hand calc", {
  p <- province_metrics(read_who_provinces())
  nk <- p[p$province == "Nord-Kivu" & p$report_id == "DON632", ]
  expect_equal(nk$crude_cfr, 1972 / 3473)
  expect_equal(nk$new_cases, 3473 - 2996)
})

test_that("compare_hcw_overall lines up dates", {
  cmp <- compare_hcw_overall(hcw_metrics(read_who_health_workers()),
                             compute_outcome_metrics(read_who_snapshots()))
  expect_equal(nrow(cmp), 2 * nrow(read_who_health_workers()))
  expect_setequal(unique(cmp$group), c("Health workers", "All confirmed cases"))
})
