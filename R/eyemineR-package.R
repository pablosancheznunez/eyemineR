#' eyemineR: mining and analysing open eye-tracking data
#'
#' A workflow for reusing eye-tracking data:
#'
#' 1. **Find and get** - [et_catalogue()] lists openly available datasets;
#'    [et_files()], [et_download()] and [et_read()] retrieve their files.
#' 2. **Harmonise** - [et_harmonise()] converts device exports into the
#'    schema described by [et_schema()], using [et_presets()] or a custom
#'    mapping.
#' 3. **Assess** - [et_quality()] reports data loss, sampling rate and
#'    precision.
#' 4. **Analyse** - [et_fixations_idt()], [et_aoi()], [et_aoi_metrics()],
#'    and, for reading data, [et_assign_words()] and [et_reading_measures()].
#' 5. **Share** - [et_metadata()], [et_fair_check()], [et_write_bids()] and
#'    [et_read_bids()].
#'
#' @keywords internal
"_PACKAGE"

#' Simulated gaze samples on two web pages
#'
#' Synthetic data from two participants viewing two pages (120 Hz, six
#' seconds per page, 1280 x 800 px screen), with fixations, saccades,
#' measurement noise and blinks.
#'
#' @format A data frame following the sample schema of [et_schema()]:
#'   `participant`, `trial`, `time_ms`, `x_px`, `y_px`, `pupil`, `eye`,
#'   `valid`.
#' @source Simulated; see `data-raw/build.R`.
"et_example_samples"

#' Areas of interest for the simulated pages
#'
#' @format A data frame with `aoi`, `x_min`, `x_max`, `y_min`, `y_max`
#'   (pixels, origin at top-left).
#' @source Simulated; see `data-raw/build.R`.
"et_example_aois"

#' Simulated reading fixations
#'
#' Fixations of two participants reading one eight-word sentence, with
#' skips, a refixation and a regression, already mapped to words.
#'
#' @format A data frame following `et_schema("fixations")` plus `word_id`.
#' @source Simulated; see `data-raw/build.R`.
"et_example_reading"

#' Word regions for the simulated reading trial
#'
#' @format A data frame with `trial`, `word_id`, `word`, `x_min`, `x_max`,
#'   `y_min`, `y_max`.
#' @source Simulated; see `data-raw/build.R`.
"et_example_words"
