# where things live in the repo
# data isn't shipped inside the package (it's in data/raw at the repo root), so
# everything that reads a file finds the repo root first

#' Find the project root
#'
#' Walks up from the working directory until it finds a folder containing both
#' `DESCRIPTION` and `data/raw`. Set `options(bvdmortality.root = "...")` to
#' override.
#'
#' @return Absolute path to the repository root.
#' @noRd
project_root <- function() {
  # manual override wins (handy in quarto, which runs from the report's folder)
  root <- getOption("bvdmortality.root")
  if (!is.null(root)) return(root)
  d <- normalizePath(getwd(), mustWork = FALSE)
  # keep going up a folder til we hit the repo
  repeat {
    if (file.exists(file.path(d, "DESCRIPTION")) && dir.exists(file.path(d, "data", "raw"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) {
      stop("Can't find the project root (a folder with DESCRIPTION and data/raw). ",
           "setwd() into the repo or set options(bvdmortality.root = ...).", call. = FALSE)
    }
    d <- parent
  }
}

# shortcuts to the main folders
#' @noRd
raw_path <- function(...) file.path(project_root(), "data", "raw", ...)

#' @noRd
processed_path <- function(...) file.path(project_root(), "data", "processed", ...)

#' @noRd
figure_path <- function(...) file.path(project_root(), "figures", ...)

#' Is the repo's data available? (FALSE inside R CMD check)
#' @noRd
has_project_data <- function() {
  !inherits(try(project_root(), silent = TRUE), "try-error")
}

#' Write a processed table (CSV) and return its path
#'
#' @param x Data frame.
#' @param kind "observational" or "synthetic" - kept in separate folders on purpose.
#' @param file File name.
#' @noRd
write_processed <- function(x, kind = c("observational", "synthetic"), file) {
  # kind forces you to say which folder - real data and fake data never mix
  kind <- match.arg(kind)
  path <- processed_path(kind, file)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(x, path)
  path
}
