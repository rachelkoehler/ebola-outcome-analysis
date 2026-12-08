# reading + checking the WHO numbers
# each row = one WHO Disease Outbreak News (DON) report, cumulative confirmed counts, DRC only

#' Path to the WHO snapshot file
#' @export
who_snapshot_path <- function() raw_path("who_bvd_drc_snapshots.csv")

#' Read WHO Disease Outbreak News snapshots
#'
#' Cumulative confirmed cases, deaths, recoveries and patients in care.
#' Blank cells = not reported, kept as `NA` (never 0).
#'
#' @param path CSV path. Defaults to the bundled file.
#' @return Tibble sorted by `data_as_of`.
#' @export
read_who_snapshots <- function(path = who_snapshot_path()) {
  readr::read_csv(
    path,
    # set col types myself so nothing gets guessed wrong
    col_types = readr::cols(
      report_id = readr::col_character(),
      data_as_of = readr::col_date(),
      confirmed_cases = readr::col_integer(),
      confirmed_deaths = readr::col_integer(),
      recoveries = readr::col_integer(),
      in_care = readr::col_integer(),
      source_url = readr::col_character()
    ),
    na = c("", "NA") # blank = WHO didn't report it. NOT the same as 0
  ) |>
    dplyr::arrange(.data$data_as_of)
}

#' Read health-worker counts from WHO reports
#'
#' WHO only reported these through mid-August, then stopped.
#' @param path CSV path.
#' @export
read_who_health_workers <- function(path = raw_path("who_bvd_drc_health_workers.csv")) {
  readr::read_csv(path, show_col_types = FALSE, na = c("", "NA")) |>
    dplyr::arrange(.data$data_as_of)
}

#' Read province-level counts from WHO reports
#'
#' Cases and deaths only - WHO doesn't give recoveries by province.
#' @param path CSV path.
#' @export
read_who_provinces <- function(path = raw_path("who_bvd_drc_provinces.csv")) {
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::arrange(.data$data_as_of, .data$province)
}

#' Validate WHO snapshots
#'
#' Basic sanity checks on the counts.
#'
#' @param df Output of [read_who_snapshots()].
#' @param strict If `TRUE`, error out when any check fails.
#' @return Tibble: `check`, `passed`, `detail`.
#' @export
validate_snapshots <- function(df, strict = FALSE) {
  counts <- df[c("confirmed_cases", "confirmed_deaths", "recoveries", "in_care")]
  nonneg <- all(as.matrix(counts) >= 0, na.rm = TRUE)

  # deaths + recoveries can't be more than cases
  # (coalesce NA -> 0 just for this check, data itself isn't touched)
  outcome_sum <- df$confirmed_deaths + dplyr::coalesce(df$recoveries, 0L)
  outcomes_le_cases <- outcome_sum <= df$confirmed_cases

  # same thing but also counting people still in care
  care_sum <- outcome_sum + dplyr::coalesce(df$in_care, 0L)
  care_le_cases <- care_sum <= df$confirmed_cases

  # cumulative counts shouldn't go down. if they do WHO revised something
  mono <- function(x) {
    x <- x[!is.na(x)]
    length(x) < 2 || all(diff(x) >= 0)
  }
  decreasing <- Filter(function(v) !mono(df[[v]]),
                       c("confirmed_cases", "confirmed_deaths", "recoveries"))

  out <- tibble::tibble(
    check = c(
      "unique report ids",
      "no missing dates",
      "counts non-negative",
      "deaths + recoveries <= cases",
      "deaths + recoveries + in care <= cases",
      "cumulative counts never decrease"
    ),
    passed = c(
      !anyDuplicated(df$report_id),
      !anyNA(df$data_as_of),
      nonneg,
      all(outcomes_le_cases),
      all(care_le_cases),
      length(decreasing) == 0
    ),
    # which report/column broke it, so i can go look
    detail = c(
      "", "", "",
      paste(df$report_id[!outcomes_le_cases], collapse = ", "),
      paste(df$report_id[!care_le_cases], collapse = ", "),
      if (length(decreasing)) paste("possible revision in:", paste(decreasing, collapse = ", ")) else ""
    )
  )

  # strict mode = stop the pipeline if the data's bad
  if (strict && !all(out$passed)) {
    stop("Snapshot validation failed: ",
         paste(out$check[!out$passed], collapse = "; "), call. = FALSE)
  }
  out
}

#' Field-level missingness of the snapshot table
#'
#' Reported vs reported zero vs not reported, for each report x field.
#' Basically a mini naniar/visdat.
#'
#' @param df Output of [read_who_snapshots()].
#' @return Long tibble: `report_id`, `data_as_of`, `field`, `status`.
#' @export
snapshot_missingness <- function(df) {
  fields <- c("confirmed_cases", "confirmed_deaths", "recoveries", "in_care")
  df |>
    dplyr::select("report_id", "data_as_of", dplyr::all_of(fields)) |>
    tidyr::pivot_longer(dplyr::all_of(fields), names_to = "field", values_to = "value") |>
    dplyr::mutate(
      status = dplyr::case_when(
        is.na(.data$value) ~ "Not reported",
        .data$value == 0 ~ "Reported zero",
        TRUE ~ "Reported"
      ),
      field = factor(.data$field, levels = rev(fields)) # cases on top in the plot
    )
}
