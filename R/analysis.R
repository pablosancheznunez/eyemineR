.et_groups <- function(d) {
  tr <- if ("trial" %in% names(d)) ifelse(is.na(d$trial), "", d$trial) else ""
  split(seq_len(nrow(d)), paste(d$participant, tr, sep = "\r"), drop = TRUE)
}

#' Data-quality indicators
#'
#' Computes indicators commonly reported to document the quality of
#' eye-tracking data, per participant and trial:
#'
#' * `sampling_hz`: effective sampling rate (from the median interval);
#' * `data_loss`: share of samples without valid gaze;
#' * `rms_s2s_px`: root mean square of sample-to-sample distances, a
#'   measure of precision. Steps larger than `max_step_px` are treated as
#'   saccades and excluded;
#' * `offscreen`: share of valid samples outside the screen, if
#'   `screen_px` is given.
#'
#' @param samples Samples following [et_schema()], e.g. from
#'   [et_harmonise()].
#' @param screen_px Optional screen resolution `c(width, height)`.
#' @param max_step_px Maximum sample-to-sample step (px) included in the
#'   precision estimate.
#' @return A data frame with one row per participant and trial.
#' @export
#' @examples
#' et_quality(et_example_samples, screen_px = c(1280, 800))
et_quality <- function(samples, screen_px = NULL, max_step_px = 20) {
  samples <- et_check_samples(samples)
  g <- .et_groups(samples)
  out <- lapply(g, function(i) {
    d <- samples[i, ]
    d <- d[order(d$time_ms), ]
    dt <- diff(d$time_ms)
    v <- d$valid
    both <- v[-1] & v[-length(v)]
    step <- sqrt(diff(d$x_px)^2 + diff(d$y_px)^2)[both]
    step <- step[step <= max_step_px]
    vx <- d$x_px[v]; vy <- d$y_px[v]
    data.frame(
      participant = d$participant[1],
      trial = d$trial[1],
      n_samples = nrow(d),
      duration_s = (max(d$time_ms) - min(d$time_ms)) / 1000,
      sampling_hz = if (length(dt)) 1000 / stats::median(dt[dt > 0]) else NA_real_,
      data_loss = mean(!v),
      rms_s2s_px = if (length(step)) sqrt(mean(step^2)) else NA_real_,
      offscreen = if (is.null(screen_px) || !any(v)) NA_real_ else
        mean(vx < 0 | vy < 0 | vx > screen_px[1] | vy > screen_px[2]),
      stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

.et_idt_one <- function(t, x, y, disp, min_n, max_gap) {
  n <- length(t)
  res <- list()
  i <- 1L
  # segment boundaries at temporal gaps (invalid samples were removed)
  seg <- cumsum(c(TRUE, diff(t) > max_gap))
  while (i <= n - min_n + 1L) {
    j <- i + min_n - 1L
    if (seg[j] != seg[i]) { i <- i + 1L; next }
    win <- i:j
    d <- (max(x[win]) - min(x[win])) + (max(y[win]) - min(y[win]))
    if (d <= disp) {
      while (j < n && seg[j + 1L] == seg[i]) {
        w2 <- i:(j + 1L)
        if ((max(x[w2]) - min(x[w2])) + (max(y[w2]) - min(y[w2])) > disp) break
        j <- j + 1L
      }
      win <- i:j
      res[[length(res) + 1L]] <- c(t[i], t[j], mean(x[win]), mean(y[win]), length(win))
      i <- j + 1L
    } else {
      i <- i + 1L
    }
  }
  if (!length(res)) return(NULL)
  m <- do.call(rbind, res)
  data.frame(start_ms = m[, 1], end_ms = m[, 2], x_px = m[, 3], y_px = m[, 4],
             n_samples = as.integer(m[, 5]))
}

#' Detect fixations with the dispersion-threshold algorithm (I-DT)
#'
#' Implements the I-DT algorithm described by Salvucci and Goldberg (2000):
#' a window covering at least `min_duration_ms` is a fixation when its
#' dispersion, \eqn{(max(x) - min(x)) + (max(y) - min(y))}, does not exceed
#' `dispersion_px`; the window is then expanded until the threshold is
#' exceeded. Invalid samples are removed, and windows never span gaps
#' longer than `max_gap_ms`.
#'
#' Thresholds should be chosen and reported in degrees of visual angle
#' where viewing geometry is known; convert them to pixels for the
#' screen, resolution and viewing distance used.
#'
#' @param samples Samples following [et_schema()].
#' @param dispersion_px Maximum dispersion in pixels.
#' @param min_duration_ms Minimum fixation duration.
#' @param max_gap_ms Maximum gap between consecutive valid samples within a
#'   fixation.
#' @return A data frame following `et_schema("fixations")`.
#' @references Salvucci, D. D., & Goldberg, J. H. (2000). Identifying
#'   fixations and saccades in eye-tracking protocols. *Proceedings of the
#'   2000 Symposium on Eye Tracking Research & Applications* (pp. 71-78).
#'   ACM. \doi{10.1145/355017.355028}
#' @export
#' @examples
#' fx <- et_fixations_idt(et_example_samples)
#' head(fx)
#' summary(fx$duration_ms)
et_fixations_idt <- function(samples, dispersion_px = 35, min_duration_ms = 100,
                             max_gap_ms = 75) {
  samples <- et_check_samples(samples)
  g <- .et_groups(samples)
  out <- lapply(g, function(i) {
    d <- samples[i, ]
    d <- d[d$valid & !is.na(d$x_px) & !is.na(d$y_px), ]
    d <- d[order(d$time_ms), ]
    if (nrow(d) < 2) return(NULL)
    dt <- stats::median(diff(d$time_ms))
    min_n <- max(2L, as.integer(ceiling(min_duration_ms / dt)) + 1L)
    f <- .et_idt_one(d$time_ms, d$x_px, d$y_px, dispersion_px, min_n, max_gap_ms)
    if (is.null(f)) return(NULL)
    data.frame(participant = d$participant[1], trial = d$trial[1],
               fixation_id = seq_len(nrow(f)), start_ms = f$start_ms, end_ms = f$end_ms,
               duration_ms = f$end_ms - f$start_ms, x_px = f$x_px, y_px = f$y_px,
               n_samples = f$n_samples, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) {
    out <- data.frame(participant = character(), trial = character(), fixation_id = integer(),
                      start_ms = numeric(), end_ms = numeric(), duration_ms = numeric(),
                      x_px = numeric(), y_px = numeric(), n_samples = integer())
  }
  rownames(out) <- NULL
  out
}

#' Assign fixations to areas of interest
#'
#' @param fixations Fixations, e.g. from [et_fixations_idt()].
#' @param aois A data frame of rectangular AOIs with `aoi`, `x_min`,
#'   `x_max`, `y_min`, `y_max` (pixels, origin at top-left) and, optionally,
#'   `trial` to define AOIs per stimulus. When AOIs overlap, the first one
#'   listed wins.
#' @return `fixations` with an added `aoi` column (`NA` outside all AOIs).
#' @export
#' @examples
#' fx <- et_aoi(et_fixations_idt(et_example_samples), et_example_aois)
#' table(fx$aoi, useNA = "ifany")
et_aoi <- function(fixations, aois) {
  need <- c("aoi", "x_min", "x_max", "y_min", "y_max")
  miss <- setdiff(need, names(aois))
  if (length(miss)) stop("`aois` lacks column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  by_trial <- "trial" %in% names(aois)
  fixations$aoi <- NA_character_
  for (k in seq_len(nrow(aois))) {
    a <- aois[k, ]
    hit <- is.na(fixations$aoi) &
      fixations$x_px >= a$x_min & fixations$x_px <= a$x_max &
      fixations$y_px >= a$y_min & fixations$y_px <= a$y_max
    if (by_trial) hit <- hit & fixations$trial == a$trial
    fixations$aoi[hit] <- a$aoi
  }
  fixations
}

#' Area-of-interest metrics
#'
#' Standard AOI measures per participant, trial and AOI:
#' `n_fixations`, `dwell_ms` (total fixation duration), `dwell_share`
#' (share of the trial's fixation time), `ttff_ms` (time to first fixation,
#' from the trial's first fixation onset), `first_fixation_ms` (duration of
#' the first fixation) and `visits` (number of separate entries).
#'
#' @param fixations Output of [et_aoi()].
#' @param include_outside Keep fixations outside all AOIs as `"(none)"`?
#' @return A data frame with one row per participant, trial and AOI.
#' @export
#' @examples
#' fx <- et_aoi(et_fixations_idt(et_example_samples), et_example_aois)
#' et_aoi_metrics(fx)
et_aoi_metrics <- function(fixations, include_outside = FALSE) {
  if (!"aoi" %in% names(fixations)) stop("Run et_aoi() first.", call. = FALSE)
  g <- .et_groups(fixations)
  out <- lapply(g, function(i) {
    d <- fixations[i, ]
    d <- d[order(d$start_ms), ]
    onset <- min(d$start_ms)
    total <- sum(d$duration_ms)
    lab <- ifelse(is.na(d$aoi), "(none)", d$aoi)
    runs <- rle(lab)
    res <- lapply(unique(lab), function(a) {
      s <- d[lab == a, ]
      data.frame(participant = d$participant[1], trial = d$trial[1], aoi = a,
                 n_fixations = nrow(s), dwell_ms = sum(s$duration_ms),
                 dwell_share = if (total > 0) sum(s$duration_ms) / total else NA_real_,
                 ttff_ms = min(s$start_ms) - onset,
                 first_fixation_ms = s$duration_ms[1],
                 visits = sum(runs$values == a), stringsAsFactors = FALSE)
    })
    do.call(rbind, res)
  })
  out <- do.call(rbind, out)
  if (!include_outside) out <- out[out$aoi != "(none)", , drop = FALSE]
  out <- out[order(out$participant, out$trial, out$aoi), ]
  rownames(out) <- NULL
  out
}
