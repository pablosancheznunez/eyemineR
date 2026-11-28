.et_cache <- new.env(parent = emptyenv())

.et_read <- function(file) {
  if (is.null(.et_cache[[file]])) {
    path <- system.file("extdata", file, package = "eyemineR", mustWork = TRUE)
    .et_cache[[file]] <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "",
                                         encoding = "UTF-8")
  }
  .et_cache[[file]]
}

#' Catalogue of open eye-tracking datasets
#'
#' A curated list of openly available eye-tracking datasets with their
#' reference publication, persistent identifier and main characteristics.
#' Only fields verified against the publications are filled (`NA` means
#' not verified); the `verified` column gives the date of verification.
#' Additions are welcome.
#'
#' @param domain Optional regular expression to filter by `domain` (e.g.
#'   `"reading"`, `"biometrics"`).
#' @return A data frame with `id`, `name`, `year`, `citation`, `doi`,
#'   `data_url`, `repository` and `record` (used by [et_files()] and
#'   [et_download()]), `licence`, `domain`, `stimulus`, `language`, `n_participants`,
#'   `device`, `sampling_hz`, `notes` and `verified`.
#' @export
#' @examples
#' et_catalogue("reading")[, c("name", "year", "n_participants", "doi")]
et_catalogue <- function(domain = NULL) {
  x <- .et_read("catalogue.csv")
  if (!is.null(domain)) x <- x[grepl(domain, x$domain, ignore.case = TRUE), , drop = FALSE]
  rownames(x) <- NULL
  x
}

#' Harmonised schema
#'
#' Describes the columns used by the package for gaze samples and fixations,
#' and their correspondence with the column names of Eye-Tracking-BIDS
#' (BIDS Extension Proposal 20).
#'
#' @param level `"samples"` or `"fixations"`.
#' @return A data frame with `column`, `type`, `unit`, `required`,
#'   `bids_name` and `description`.
#' @export
#' @examples
#' et_schema()
et_schema <- function(level = c("samples", "fixations")) {
  level <- match.arg(level)
  x <- .et_read("schema.csv")
  x <- x[x$level == level, setdiff(names(x), "level")]
  rownames(x) <- NULL
  x
}

#' Import presets for common device exports
#'
#' Column-name candidates and units for exports from common eye-tracking
#' software. Export formats change between software versions and settings,
#' so presets are starting points: check them against your files and pass a
#' custom `map` to [et_harmonise()] when needed.
#'
#' @param preset Optional preset name; `NULL` returns all.
#' @return A data frame with `preset`, `field`, `candidates` (alternatives
#'   separated by `";"`) and `unit`.
#' @export
#' @examples
#' unique(et_presets()$preset)
#' et_presets("pupil_labs_cloud")
et_presets <- function(preset = NULL) {
  x <- .et_read("presets.csv")
  if (!is.null(preset)) {
    if (!preset %in% x$preset) stop("Unknown preset. Available: ",
                                    paste(unique(x$preset), collapse = ", "), call. = FALSE)
    x <- x[x$preset == preset, , drop = FALSE]
  }
  rownames(x) <- NULL
  x
}

#' Path to example export files
#'
#' Synthetic files in the format of device exports, for demonstrating
#' [et_harmonise()].
#'
#' @param name `"pupil_labs_gaze"` or `"eyelink_sample_report"`; `NULL`
#'   lists them.
#' @return A file path or a character vector of names.
#' @export
#' @examples
#' et_example_file()
et_example_file <- function(name = NULL) {
  files <- c(pupil_labs_gaze = "example_pupil_labs_gaze.csv",
             eyelink_sample_report = "example_eyelink_sample_report.txt")
  if (is.null(name)) return(names(files))
  if (!name %in% names(files)) stop("Unknown example file.", call. = FALSE)
  system.file("extdata", files[[name]], package = "eyemineR", mustWork = TRUE)
}
