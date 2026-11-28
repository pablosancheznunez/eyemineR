test_that("reading measures match hand-computed values", {
  rm <- et_reading_measures(et_example_reading, words = et_example_words)
  p1 <- rm[rm$participant == "P01", ]
  w <- function(k, v) p1[[v]][p1$word_id == k]
  expect_equal(nrow(p1), 8)
  expect_true(w(1, "skipped")); expect_equal(w(1, "trt"), 0)
  expect_equal(w(2, "ffd"), 210); expect_equal(w(2, "gd"), 390)
  expect_true(is.na(w(2, "sfd"))); expect_equal(w(2, "n_first_pass"), 2)
  expect_equal(w(3, "sfd"), 230)
  expect_true(w(4, "skipped"))
  expect_equal(w(5, "gd"), 250); expect_equal(w(5, "trt"), 440); expect_equal(w(5, "reg_in"), 1)
  expect_true(w(6, "reg_out")); expect_equal(w(6, "gd"), 220)
  expect_equal(w(6, "gopast"), 220 + 190 + 160); expect_equal(w(6, "trt"), 380)
  expect_equal(w(8, "word"), "everyone.")
})

test_that("reading measures without word table use fixated words only", {
  rm <- et_reading_measures(et_example_reading)
  expect_false(any(rm$participant == "P01" & rm$word_id == 1))
  expect_error(et_reading_measures(et_example_reading[, -1]), "lacks")
})

test_that("fixations can be assigned to word regions", {
  fx <- et_example_reading[, setdiff(names(et_example_reading), "word_id")]
  a <- et_assign_words(fx, et_example_words)
  expect_equal(a$word_id, et_example_reading$word_id)
  expect_error(et_assign_words(fx, data.frame(word_id = 1)), "lacks")
})

test_that("repository API responses are parsed", {
  fig <- list(list(name = "a.zip", size = 10, download_url = "https://x/a"),
              list(name = "b.csv", size = 5, download_url = "https://x/b"))
  expect_equal(eyemineR:::.et_parse_figshare(fig)$name, c("a.zip", "b.csv"))
  zen <- list(files = list(list(key = "d.csv", size = 3, links = list(self = "https://z/d"))))
  expect_equal(eyemineR:::.et_parse_zenodo(zen)$url, "https://z/d")
  osf <- list(data = list(
    list(attributes = list(kind = "file", name = "f.csv", size = 7),
         links = list(download = "https://osf.io/download/f")),
    list(attributes = list(kind = "folder", name = "raw"),
         relationships = list(files = list(links = list(related = list(href = "https://api/raw")))))),
    links = list(`next` = NULL))
  pg <- eyemineR:::.et_parse_osf_page(osf)
  expect_equal(pg$files$path, "f.csv")
  expect_equal(pg$folders[[1]]$path, "raw/")
  expect_equal(nrow(eyemineR:::.et_parse_figshare(list())), 0)
})

test_that("download guards work without network", {
  files <- data.frame(name = "big.zip", path = "big.zip", size = 2e9, url = "https://x")
  expect_error(et_download("gazebase", files = files, dir = tempdir()), "max_size_mb")
  expect_error(et_download("gazebase", pattern = "nomatch", files = files, dir = tempdir()),
               "No files")
  expect_error(et_files("zuco"), "No repository access")
  expect_error(et_files("nope"), "Unknown dataset")
  expect_match(et_cache_dir(), "eyemineR")
})

test_that("et_read guesses separators and missing codes", {
  el <- et_read(et_example_file("eyelink_sample_report"))
  expect_true("LEFT_GAZE_X" %in% names(el))
  expect_true(anyNA(el$LEFT_GAZE_X))
  f <- tempfile(fileext = ".csv"); writeLines(c("a;b", "1;.", "2;3"), f)
  expect_equal(et_read(f)$b, c(NA, 3))
})
