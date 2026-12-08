# data.R tests - file loads, NA stays NA, validator catches bad counts
# run w/ devtools::test()

# these need the repo's data/raw folder, which isn't there during R CMD check
skip_if_not(has_project_data(), "repo data not available")

test_that("bundled WHO snapshots load and pass validation", {
  s <- read_who_snapshots()
  expect_s3_class(s, "tbl_df")
  expect_true(all(c("confirmed_cases", "confirmed_deaths", "recoveries", "in_care") %in% names(s)))
  expect_false(is.unsorted(s$data_as_of))
  v <- validate_snapshots(s)
  expect_true(all(v$passed))
})

test_that("blank cells stay NA and are never treated as zero", {
  s <- read_who_snapshots()
  expect_true(is.na(s$recoveries[s$report_id == "DON606"]))
  miss <- snapshot_missingness(s)
  expect_equal(
    as.character(miss$status[miss$report_id == "DON606" & miss$field == "recoveries"]),
    "Not reported"
  )
})

test_that("validation catches impossible and decreasing counts", {
  bad <- tibble::tibble(
    report_id = c("a", "b"), data_as_of = as.Date(c("2026-01-01", "2026-01-08")),
    confirmed_cases = c(100L, 90L), confirmed_deaths = c(60L, 50L),
    recoveries = c(50L, 30L), in_care = c(NA, NA), source_url = ""
  )
  v <- validate_snapshots(bad)
  expect_false(v$passed[v$check == "deaths + recoveries <= cases"])
  expect_false(v$passed[v$check == "cumulative counts never decrease"])
  expect_error(validate_snapshots(bad, strict = TRUE), "validation failed")
})

test_that("WHO 2 December figures reproduce the published CFR", {
  m <- compute_outcome_metrics(read_who_snapshots())
  last <- m[m$report_id == "DON632", ]
  expect_equal(round(last$crude_cfr, 3), 0.495)
  expect_equal(last$unresolved, 2829L)
  expect_equal(last$unaccounted, 1635L)
})
