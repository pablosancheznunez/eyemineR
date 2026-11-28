.et_time_factor <- c(ns = 1e-6, us = 1e-3, ms = 1, s = 1000)

.et_num <- function(x) suppressWarnings(as.numeric(as.character(x)))

#' Harmonise a device export into the common sample schema
#'
#' Renames columns, converts time to milliseconds and coordinates to
#' pixels, flags invalid samples and returns a data frame following
#' [et_schema()]. Columns are matched through a preset (see [et_presets()])
#' or an explicit `map`; entries in `map` override the preset.
#'
#' Samples are flagged as invalid when coordinates are missing, when a
#' validity column says so, or when both coordinates are exactly zero
#' (a common code for track loss).
#'
#' @param data A data frame (e.g. read with [utils::read.csv()]) or a path
#'   to a delimited text file.
#' @param preset Optional preset name from [et_presets()].
#' @param map Optional named character vector mapping fields (`time`, `x`,
#'   `y`, and optionally `participant`, `trial`, `pupil`, `valid`) to column
#'   names in `data`.
#' @param time_unit Unit of the time column (`"ns"`, `"us"`, `"ms"`, `"s"`);
#'   taken from the preset when available.
#' @param coord_unit `"px"` or `"normalised"` (0-1); taken from the preset
#'   when available.
#' @param screen_px Screen resolution `c(width, height)`, required for
#'   normalised coordinates.
#' @param participant Participant identifier to use when the data have no
#'   participant column.
#' @param eye `"left"`, `"right"`, `"binocular"` or `"unknown"`.
#' @param relative_time Subtract the first timestamp of each participant and
#'   trial, so that time starts at 0?
#' @param valid_values Values of the validity column that mean "valid".
#' @return A data frame with class `et_samples` and the columns of
#'   `et_schema("samples")`.
#' @export
#' @examples
#' s <- et_harmonise(et_example_file("pupil_labs_gaze"),
#'                   preset = "pupil_labs_cloud", participant = "P01")
#' head(s)
#' el <- et_harmonise(et_example_file("eyelink_sample_report"),
#'                    preset = "eyelink_sample_report", eye = "left")
#' mean(el$valid)
et_harmonise <- function(data, preset = NULL, map = NULL, time_unit = NULL,
                         coord_unit = NULL, screen_px = NULL, participant = NULL,
                         eye = c("unknown", "left", "right", "binocular"),
                         relative_time = TRUE, valid_values = c("1", "TRUE", "true", "0_valid", "Valid")) {
  eye <- match.arg(eye)
  if (is.character(data) && length(data) == 1L) {
    sep <- if (grepl("\\.(tsv|txt)$", data, ignore.case = TRUE)) "\t" else ","
    data <- utils::read.delim(data, sep = sep, stringsAsFactors = FALSE,
                              check.names = FALSE, encoding = "UTF-8")
  }
  if (!is.data.frame(data)) stop("`data` must be a data frame or a file path.", call. = FALSE)
  fields <- c("participant", "trial", "time", "x", "y", "pupil", "valid")
  cols <- stats::setNames(rep(NA_character_, length(fields)), fields)
  if (!is.null(preset)) {
    pr <- et_presets(preset)
    for (i in seq_len(nrow(pr))) {
      cand <- strsplit(pr$candidates[i], ";", fixed = TRUE)[[1]]
      hit <- cand[cand %in% names(data)]
      if (length(hit)) cols[[pr$field[i]]] <- hit[1]
      if (pr$field[i] == "time" && is.null(time_unit) && !is.na(pr$unit[i])) time_unit <- pr$unit[i]
      if (pr$field[i] == "x" && is.null(coord_unit) && !is.na(pr$unit[i])) coord_unit <- pr$unit[i]
    }
  }
  if (!is.null(map)) {
    bad <- setdiff(names(map), fields)
    if (length(bad)) stop("Unknown field(s) in `map`: ", paste(bad, collapse = ", "), call. = FALSE)
    cols[names(map)] <- map
  }
  for (f in c("time", "x", "y")) {
    if (is.na(cols[[f]])) stop("No column found for required field `", f,
                               "`. Supply it through `map`.", call. = FALSE)
  }
  used <- stats::na.omit(cols)
  miss <- setdiff(used, names(data))
  if (length(miss)) stop("Column(s) not in data: ", paste(miss, collapse = ", "), call. = FALSE)
  time_unit <- if (is.null(time_unit)) "ms" else time_unit
  if (!time_unit %in% names(.et_time_factor)) stop("`time_unit` must be ns, us, ms or s.", call. = FALSE)
  coord_unit <- if (is.null(coord_unit)) "px" else match.arg(coord_unit, c("px", "normalised"))

  n <- nrow(data)
  x <- .et_num(data[[cols[["x"]]]]); y <- .et_num(data[[cols[["y"]]]])
  if (coord_unit == "normalised") {
    if (is.null(screen_px) || length(screen_px) != 2) {
      stop("`screen_px = c(width, height)` is required for normalised coordinates.", call. = FALSE)
    }
    x <- x * screen_px[1]; y <- y * screen_px[2]
  }
  out <- data.frame(
    participant = if (!is.na(cols[["participant"]])) as.character(data[[cols[["participant"]]]])
                  else rep(if (is.null(participant)) "unknown" else participant, n),
    trial = if (!is.na(cols[["trial"]])) as.character(data[[cols[["trial"]]]]) else rep(NA_character_, n),
    time_ms = .et_num(data[[cols[["time"]]]]) * .et_time_factor[[time_unit]],
    x_px = x, y_px = y,
    pupil = if (!is.na(cols[["pupil"]])) .et_num(data[[cols[["pupil"]]]]) else rep(NA_real_, n),
    eye = eye, stringsAsFactors = FALSE)
  valid <- !is.na(out$x_px) & !is.na(out$y_px) & !(out$x_px == 0 & out$y_px == 0)
  if (!is.na(cols[["valid"]])) valid <- valid & as.character(data[[cols[["valid"]]]]) %in% valid_values
  out$valid <- valid
  out$x_px[!valid] <- NA; out$y_px[!valid] <- NA
  if (relative_time) {
    key <- paste(out$participant, out$trial, sep = "\r")
    out$time_ms <- out$time_ms - stats::ave(out$time_ms, key, FUN = function(v) min(v, na.rm = TRUE))
  }
  out <- out[order(out$participant, out$trial, out$time_ms), ]
  rownames(out) <- NULL
  class(out) <- c("et_samples", "data.frame")
  out
}

#' Check that a data frame follows the sample schema
#'
#' @param samples A data frame.
#' @return `samples`, invisibly, with class `et_samples`; an error is raised
#'   if required columns are missing or have the wrong type.
#' @export
#' @examples
#' et_check_samples(et_example_samples)
et_check_samples <- function(samples) {
  sc <- et_schema("samples")
  req <- sc$column[sc$required == "yes"]
  miss <- setdiff(req, names(samples))
  if (length(miss)) stop("Missing required column(s): ", paste(miss, collapse = ", "),
                         ". See et_schema().", call. = FALSE)
  for (v in c("time_ms", "x_px", "y_px")) {
    if (!is.numeric(samples[[v]])) stop("`", v, "` must be numeric.", call. = FALSE)
  }
  if (!is.logical(samples$valid)) stop("`valid` must be logical.", call. = FALSE)
  if (!"trial" %in% names(samples)) samples$trial <- NA_character_
  class(samples) <- unique(c("et_samples", class(samples)))
  invisible(samples)
}
