#' Assign fixations to words
#'
#' Maps fixations to word regions (rectangular interest areas), adding a
#' `word_id` column. Word regions are usually provided with reading
#' corpora or can be derived from the stimulus layout.
#'
#' @param fixations Fixations, e.g. from [et_fixations_idt()].
#' @param words A data frame with `word_id` (position of the word in the
#'   text, increasing in reading order), `x_min`, `x_max`, `y_min`, `y_max`
#'   and, optionally, `trial` and `word`.
#' @return `fixations` with an added `word_id` (`NA` outside all words).
#' @export
#' @examples
#' fx <- et_example_reading[, setdiff(names(et_example_reading), "word_id")]
#' table(et_assign_words(fx, et_example_words)$word_id)
et_assign_words <- function(fixations, words) {
  need <- c("word_id", "x_min", "x_max", "y_min", "y_max")
  miss <- setdiff(need, names(words))
  if (length(miss)) stop("`words` lacks column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  aois <- words
  aois$aoi <- as.character(words$word_id)
  out <- et_aoi(fixations, aois[, intersect(c("aoi", "x_min", "x_max", "y_min", "y_max", "trial"),
                                            names(aois))])
  out$word_id <- as.integer(out$aoi)
  out$aoi <- NULL
  out
}

.et_reading_one <- function(w, dur, all_words) {
  n <- length(w)
  res <- lapply(all_words, function(k) {
    idx <- which(w == k)
    trt <- sum(dur[idx])
    first <- if (length(idx)) idx[1] else NA_integer_
    # first-pass: word entered before any word to its right was fixated
    seen_right <- if (is.na(first)) TRUE else any(w[seq_len(first - 1L)] > k, na.rm = TRUE)
    if (is.na(first) || seen_right) {
      return(data.frame(word_id = k, skipped = TRUE, ffd = NA_real_, sfd = NA_real_,
                        gd = NA_real_, gopast = NA_real_, trt = trt,
                        n_fixations = length(idx), n_first_pass = 0L,
                        reg_out = NA, reg_in = sum(diff(w) < 0 & w[-1] == k, na.rm = TRUE)))
    }
    j <- first
    while (j < n && !is.na(w[j + 1L]) && w[j + 1L] == k) j <- j + 1L
    fp <- first:j
    exit <- if (j < n) w[j + 1L] else NA
    right <- which(seq_len(n) > first & !is.na(w) & w > k)
    gp_end <- if (length(right)) right[1] - 1L else n
    prev <- c(NA, w[-n])
    data.frame(
      word_id = k, skipped = FALSE,
      ffd = dur[first],
      sfd = if (length(fp) == 1L) dur[first] else NA_real_,
      gd = sum(dur[fp]),
      gopast = sum(dur[first:gp_end]),
      trt = trt,
      n_fixations = length(idx),
      n_first_pass = length(fp),
      reg_out = !is.na(exit) && exit < k,
      reg_in = sum(!is.na(prev) & w == k & prev > k, na.rm = TRUE))
  })
  do.call(rbind, res)
}

#' Word-level reading measures
#'
#' Computes the standard eye-movement measures of reading research for each
#' word, per participant and trial, from a time-ordered sequence of
#' fixations with word indices:
#'
#' * `skipped`: the word was not fixated during first-pass reading (it was
#'   never fixated, or only after a word to its right);
#' * `ffd`: first fixation duration;
#' * `sfd`: single fixation duration (when first pass has one fixation);
#' * `gd`: gaze duration (sum of first-pass fixations);
#' * `gopast`: go-past or regression-path duration (from the first
#'   fixation on the word until a word to its right is fixated);
#' * `trt`: total reading time;
#' * `n_fixations`, `n_first_pass`;
#' * `reg_out`: first pass ended with a regression to an earlier word;
#' * `reg_in`: number of regressions into the word from later words.
#'
#' Fixations outside words (`NA` word index) are kept in the sequence: they
#' end first-pass reading but contribute to no word.
#'
#' @param fixations Fixations with `participant`, `start_ms`,
#'   `duration_ms`, a word-index column and, optionally, `trial`.
#' @param words Optional data frame of words (`word_id` and, optionally,
#'   `trial` and `word`). When given, every word appears in the output,
#'   including words never fixated, and the word text is added.
#' @param word_col Name of the word-index column in `fixations`.
#' @return A data frame with one row per participant, trial and word.
#' @references Rayner, K. (1998). Eye movements in reading and information
#'   processing: 20 years of research. *Psychological Bulletin*, 124(3),
#'   372-422. \doi{10.1037/0033-2909.124.3.372}
#' @export
#' @examples
#' rm <- et_reading_measures(et_example_reading, words = et_example_words)
#' rm[rm$participant == "P01", c("word", "skipped", "ffd", "gd", "gopast", "trt", "reg_out")]
et_reading_measures <- function(fixations, words = NULL, word_col = "word_id") {
  need <- c("participant", "start_ms", "duration_ms", word_col)
  miss <- setdiff(need, names(fixations))
  if (length(miss)) stop("`fixations` lacks column(s): ", paste(miss, collapse = ", "),
                         call. = FALSE)
  if (!"trial" %in% names(fixations)) fixations$trial <- NA_character_
  g <- .et_groups(fixations)
  out <- lapply(g, function(i) {
    d <- fixations[i, ]
    d <- d[order(d$start_ms), ]
    w <- as.integer(d[[word_col]])
    if (!is.null(words)) {
      ww <- if ("trial" %in% names(words) && !is.na(d$trial[1]))
        words[words$trial == d$trial[1], ] else words
      all_words <- sort(unique(ww$word_id))
    } else {
      all_words <- sort(unique(stats::na.omit(w)))
    }
    if (!length(all_words)) return(NULL)
    r <- .et_reading_one(w, d$duration_ms, all_words)
    cbind(participant = d$participant[1], trial = d$trial[1], r, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (!is.null(words) && "word" %in% names(words) && !is.null(out)) {
    key_w <- if ("trial" %in% names(words)) paste(words$trial, words$word_id) else words$word_id
    key_o <- if ("trial" %in% names(words)) paste(out$trial, out$word_id) else out$word_id
    out$word <- words$word[match(key_o, key_w)]
    out <- out[, c("participant", "trial", "word_id", "word",
                   setdiff(names(out), c("participant", "trial", "word_id", "word")))]
  }
  rownames(out) <- NULL
  out
}
