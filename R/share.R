#' Metadata fields for sharing eye-tracking data
#'
#' Fields of the sidecar JSON used by [et_metadata()] and checked by
#' [et_fair_check()]. Field names follow Eye-Tracking-BIDS (BIDS Extension
#' Proposal 20) where available; three additional fields (`License`,
#' `DatasetDOI`, `HowToAcknowledge`) support reuse. Check the current BIDS
#' specification before publishing a dataset.
#'
#' @return A data frame with `field`, `level` (`"required"`,
#'   `"recommended"` or `"reuse"`) and `description`.
#' @export
#' @examples
#' et_metadata_fields()
et_metadata_fields <- function() .et_read("metadata_fields.csv")

#' Build sidecar metadata
#'
#' Creates the metadata list written next to each recording by
#' [et_write_bids()]. `SamplingFrequency`, `StartTime`, `Columns` and
#' `PhysioType` are filled automatically when samples are supplied.
#'
#' @param samples Optional samples, used to estimate the sampling
#'   frequency.
#' @param recorded_eye `"left"`, `"right"` or `"both"`.
#' @param ... Further fields, e.g. `Manufacturer = "SR Research"`,
#'   `ScreenResolution = c(1280, 800)`, `License = "CC-BY-4.0"`.
#' @return A named list.
#' @export
#' @examples
#' m <- et_metadata(et_example_samples, recorded_eye = "left",
#'                  Manufacturer = "Simulated", ScreenResolution = c(1280, 800))
#' str(m)
et_metadata <- function(samples = NULL, recorded_eye = c("left", "right", "both"), ...) {
  recorded_eye <- match.arg(recorded_eye)
  m <- list(
    SamplingFrequency = NA_real_,
    StartTime = 0,
    Columns = c("timestamp", "x_coordinate", "y_coordinate", "pupil_size"),
    PhysioType = "eyetrack",
    RecordedEye = recorded_eye,
    SampleCoordinateSystem = "gaze-on-screen",
    EnvironmentCoordinates = "top-left",
    timestamp = list(Description = "Time of the sample.", Units = "ms")
  )
  if (!is.null(samples)) {
    q <- et_quality(samples)
    m$SamplingFrequency <- round(stats::median(q$sampling_hz, na.rm = TRUE), 3)
  }
  extra <- list(...)
  m[names(extra)] <- extra
  m
}

#' Check the completeness of sidecar metadata
#'
#' Reports which required, recommended and reuse fields (see
#' [et_metadata_fields()]) are present and non-empty.
#'
#' @param meta A metadata list (from [et_metadata()]) or a path to a JSON
#'   sidecar.
#' @return A data frame with `field`, `level` and `present`, with attribute
#'   `score`: the share of fields present per level.
#' @export
#' @examples
#' chk <- et_fair_check(et_metadata(et_example_samples, License = "CC-BY-4.0"))
#' attr(chk, "score")
et_fair_check <- function(meta) {
  if (is.character(meta) && length(meta) == 1L) meta <- jsonlite::read_json(meta, simplifyVector = TRUE)
  f <- et_metadata_fields()
  ok <- vapply(f$field, function(k) {
    v <- meta[[k]]
    !is.null(v) && length(v) > 0 && !all(is.na(v)) && !identical(v, "")
  }, logical(1))
  out <- data.frame(field = f$field, level = f$level, present = unname(ok),
                    stringsAsFactors = FALSE)
  attr(out, "score") <- tapply(out$present, out$level, mean)
  out
}

.et_label <- function(x) gsub("[^A-Za-z0-9]", "", x)

#' Write samples in a BIDS-style layout
#'
#' Writes one headerless, gzip-compressed TSV (`*_physio.tsv.gz`) and one
#' JSON sidecar per participant, trial and eye, under
#' `sub-<label>/beh/`, together with a minimal `dataset_description.json`.
#' Following the convention proposed for Eye-Tracking-BIDS, the recording
#' label is `eye1` for the left eye and `eye2` for the right eye.
#'
#' @param samples Samples following [et_schema()].
#' @param dir Output directory (created if needed).
#' @param task Task label.
#' @param meta Sidecar metadata from [et_metadata()]; `RecordedEye` is set
#'   per file.
#' @param name Dataset name for `dataset_description.json`.
#' @param bids_version Optional BIDS version to declare.
#' @return The paths of the written files, invisibly.
#' @export
#' @examples
#' d <- file.path(tempdir(), "bids_example")
#' files <- et_write_bids(et_example_samples, d, task = "webpages",
#'                        meta = et_metadata(Manufacturer = "Simulated"))
#' basename(files)
#' unlink(d, recursive = TRUE)
et_write_bids <- function(samples, dir, task = "task", meta = et_metadata(),
                          name = "Eye-tracking dataset", bids_version = NULL) {
  samples <- et_check_samples(samples)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  desc <- list(Name = name, DatasetType = "raw",
               GeneratedBy = list(list(Name = "eyemineR",
                                       Version = as.character(utils::packageVersion("eyemineR")))))
  if (!is.null(bids_version)) desc$BIDSVersion <- bids_version
  files <- file.path(dir, "dataset_description.json")
  jsonlite::write_json(desc, files, auto_unbox = TRUE, pretty = TRUE)
  eye <- if ("eye" %in% names(samples)) samples$eye else "unknown"
  eye[is.na(eye)] <- "unknown"
  tr <- ifelse(is.na(samples$trial), "", samples$trial)
  key <- paste(samples$participant, tr, eye, sep = "\r")
  for (k in unique(key)) {
    d <- samples[key == k, ]
    e <- eye[key == k][1]
    rec <- if (e == "right") "eye2" else "eye1"
    sub <- .et_label(d$participant[1])
    run <- if (nzchar(tr[key == k][1])) paste0("_acq-", .et_label(tr[key == k][1])) else ""
    base <- sprintf("sub-%s_task-%s%s_recording-%s_physio", sub, .et_label(task), run, rec)
    sd <- file.path(dir, paste0("sub-", sub), "beh")
    dir.create(sd, recursive = TRUE, showWarnings = FALSE)
    tsv <- file.path(sd, paste0(base, ".tsv.gz"))
    con <- gzfile(tsv, "w")
    utils::write.table(data.frame(d$time_ms, d$x_px, d$y_px, d$pupil), con, sep = "\t",
                       row.names = FALSE, col.names = FALSE, na = "n/a", quote = FALSE)
    close(con)
    m <- meta
    m$RecordedEye <- if (e %in% c("left", "right")) e else if (e == "binocular") "both" else meta$RecordedEye
    if (is.na(m$SamplingFrequency)) {
      dt <- stats::median(diff(sort(d$time_ms)))
      m$SamplingFrequency <- round(1000 / dt, 3)
    }
    m$StartTime <- min(d$time_ms) / 1000
    js <- file.path(sd, paste0(base, ".json"))
    jsonlite::write_json(m, js, auto_unbox = TRUE, pretty = TRUE, digits = NA)
    files <- c(files, tsv, js)
  }
  invisible(files)
}

#' Read samples from a BIDS-style layout
#'
#' Reads the `*_recording-eye*_physio.tsv.gz` files and their JSON sidecars
#' written by [et_write_bids()] (or by other tools following the same
#' convention) back into the sample schema.
#'
#' @param dir Root directory of the dataset.
#' @return A data frame with class `et_samples`. Column order is taken from
#'   the `Columns` field of each sidecar.
#' @export
#' @examples
#' d <- file.path(tempdir(), "bids_roundtrip")
#' et_write_bids(et_example_samples, d, task = "webpages")
#' s <- et_read_bids(d)
#' nrow(s) == nrow(et_example_samples)
#' unlink(d, recursive = TRUE)
et_read_bids <- function(dir) {
  tsvs <- list.files(dir, pattern = "_recording-eye[0-9]+_physio\\.tsv\\.gz$",
                     recursive = TRUE, full.names = TRUE)
  if (!length(tsvs)) stop("No *_recording-eye*_physio.tsv.gz files found in `dir`.", call. = FALSE)
  map <- c(timestamp = "time_ms", x_coordinate = "x_px", y_coordinate = "y_px",
           pupil_size = "pupil")
  out <- lapply(tsvs, function(f) {
    js <- sub("\\.tsv\\.gz$", ".json", f)
    meta <- if (file.exists(js)) jsonlite::read_json(js, simplifyVector = TRUE) else list()
    cols <- if (!is.null(meta$Columns)) meta$Columns else names(map)
    d <- utils::read.delim(f, header = FALSE, na.strings = "n/a", col.names = cols)
    b <- basename(f)
    rec <- sub(".*_recording-(eye[0-9]+)_.*", "\\1", b)
    s <- data.frame(
      participant = sub("^sub-([^_]+)_.*", "\\1", b),
      trial = if (grepl("_acq-", b)) sub(".*_acq-([^_]+)_.*", "\\1", b) else NA_character_,
      time_ms = if ("timestamp" %in% cols) d$timestamp else NA_real_,
      x_px = if ("x_coordinate" %in% cols) d$x_coordinate else NA_real_,
      y_px = if ("y_coordinate" %in% cols) d$y_coordinate else NA_real_,
      pupil = if ("pupil_size" %in% cols) d$pupil_size else NA_real_,
      eye = if (!is.null(meta$RecordedEye) && meta$RecordedEye %in% c("left", "right"))
        meta$RecordedEye else if (rec == "eye2") "right" else "left",
      stringsAsFactors = FALSE)
    s$valid <- !is.na(s$x_px) & !is.na(s$y_px)
    s
  })
  out <- do.call(rbind, out)
  out <- out[order(out$participant, out$trial, out$time_ms), ]
  rownames(out) <- NULL
  class(out) <- c("et_samples", "data.frame")
  out
}
