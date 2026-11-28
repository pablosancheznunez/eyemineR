test_that("catalogue entries are well formed", {
  cat <- et_catalogue()
  expect_gte(nrow(cat), 8)
  expect_false(anyDuplicated(cat$id) > 0)
  expect_true(all(is.na(cat$doi) | grepl("^10\\.", cat$doi)))
  expect_true(all(!is.na(cat$doi) | !is.na(cat$data_url)))
  expect_true(all(grepl("reading", et_catalogue("reading")$domain)))
})

test_that("schema and presets load", {
  expect_true(all(c("time_ms", "x_px", "y_px", "valid") %in% et_schema()$column))
  expect_true("duration_ms" %in% et_schema("fixations")$column)
  expect_setequal(unique(et_presets()$preset),
                  c("pupil_labs_cloud", "eyelink_sample_report", "gazepoint", "tobii_pro_lab"))
  expect_error(et_presets("nope"), "Unknown preset")
})

test_that("Pupil Labs export is harmonised to milliseconds from zero", {
  s <- et_harmonise(et_example_file("pupil_labs_gaze"), preset = "pupil_labs_cloud",
                    participant = "P01")
  expect_s3_class(s, "et_samples")
  expect_equal(s$time_ms[1], 0)
  expect_equal(stats::median(diff(s$time_ms)), 1000 / 120, tolerance = 1e-3)
  expect_true(all(is.na(s$x_px[!s$valid])))
})

test_that("EyeLink sample report codes missing gaze as invalid", {
  el <- et_harmonise(et_example_file("eyelink_sample_report"),
                     preset = "eyelink_sample_report", eye = "left")
  expect_equal(unique(el$participant), "P01")
  ref <- et_example_samples[et_example_samples$participant == "P01" &
                              et_example_samples$trial == "page_A", ]
  expect_equal(mean(el$valid), mean(ref$valid))
})

test_that("custom maps, units and normalised coordinates work", {
  raw <- data.frame(t = c(0, 0.5, 1), gx = c(0.5, 0.25, NA), gy = c(0.5, 0.5, 0.1))
  s <- et_harmonise(raw, map = c(time = "t", x = "gx", y = "gy"), time_unit = "s",
                    coord_unit = "normalised", screen_px = c(1000, 800))
  expect_equal(s$time_ms, c(0, 500, 1000))
  expect_equal(s$x_px[1:2], c(500, 250))
  expect_equal(s$valid, c(TRUE, TRUE, FALSE))
  expect_error(et_harmonise(raw, map = c(time = "t", x = "gx", y = "gy"),
                            coord_unit = "normalised"), "screen_px")
  expect_error(et_harmonise(raw, map = c(time = "t")), "required field")
  expect_error(et_harmonise(raw, map = c(time = "t", x = "nope", y = "gy")), "not in data")
})

test_that("quality indicators are plausible", {
  q <- et_quality(et_example_samples, screen_px = c(1280, 800))
  expect_equal(nrow(q), 4)
  expect_true(all(abs(q$sampling_hz - 120) < 0.1))
  expect_true(all(q$data_loss > 0 & q$data_loss < 0.2))
  expect_true(all(q$rms_s2s_px > 2 & q$rms_s2s_px < 10))
  expect_error(et_quality(data.frame(a = 1)), "Missing required")
})

test_that("I-DT recovers a synthetic fixation sequence", {
  t <- seq(0, 990, by = 10)
  x <- c(rep(100, 30), seq(100, 500, length.out = 5), rep(500, 65))
  s <- data.frame(participant = "a", trial = "t", time_ms = t, x_px = x, y_px = 100,
                  valid = TRUE)
  f <- et_fixations_idt(s, dispersion_px = 20, min_duration_ms = 100)
  expect_equal(nrow(f), 2)
  expect_equal(f$x_px, c(100, 500))
  expect_equal(f$start_ms, c(0, 340))
})

test_that("I-DT does not bridge long gaps", {
  t <- c(seq(0, 200, 10), seq(500, 700, 10))
  s <- data.frame(participant = "a", time_ms = t, x_px = 100, y_px = 100, valid = TRUE)
  f <- et_fixations_idt(s, min_duration_ms = 100, max_gap_ms = 75)
  expect_equal(nrow(f), 2)
  expect_equal(nrow(et_fixations_idt(s[1:3, ])), 0)
})

test_that("AOI assignment and metrics are consistent", {
  fx <- et_aoi(et_fixations_idt(et_example_samples), et_example_aois)
  m <- et_aoi_metrics(fx)
  expect_true(all(m$aoi %in% et_example_aois$aoi))
  expect_true(all(m$visits >= 1 & m$visits <= m$n_fixations))
  tot <- tapply(m$dwell_share, paste(m$participant, m$trial), sum)
  expect_true(all(tot <= 1 + 1e-9))
  expect_error(et_aoi(fx, data.frame(aoi = "a")), "lacks")
  expect_error(et_aoi_metrics(et_fixations_idt(et_example_samples)), "et_aoi")
})

test_that("BIDS-style round trip preserves the data", {
  d <- file.path(tempdir(), "et_bids_test")
  on.exit(unlink(d, recursive = TRUE))
  files <- et_write_bids(et_example_samples, d, task = "web",
                         meta = et_metadata(Manufacturer = "Simulated"))
  expect_true(any(grepl("recording-eye1_physio.tsv.gz$", files)))
  expect_false(any(grepl("^timestamp", readLines(gzfile(files[2]), n = 1))))
  r <- et_read_bids(d)
  ref <- et_example_samples[order(et_example_samples$participant,
                                  et_example_samples$trial, et_example_samples$time_ms), ]
  expect_equal(nrow(r), nrow(ref))
  expect_equal(r$x_px, ref$x_px)
  expect_equal(r$valid, ref$valid)
  empty <- file.path(tempdir(), "et_empty_dir")
  dir.create(empty, showWarnings = FALSE)
  expect_error(et_read_bids(empty), "No")
})

test_that("metadata and FAIR check", {
  m <- et_metadata(et_example_samples, License = "CC-BY-4.0", DatasetDOI = "10.1234/x")
  expect_equal(round(m$SamplingFrequency), 120)
  chk <- et_fair_check(m)
  expect_true(all(chk$present[chk$level == "required"]))
  expect_equal(unname(attr(chk, "score")["required"]), 1)
  expect_lt(unname(attr(chk, "score")["recommended"]), 1)
})
