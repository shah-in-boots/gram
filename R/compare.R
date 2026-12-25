# Putting a mapping point beside the EP study. The two systems record the same
# patient at the same moment but keep separate clocks and different sample
# rates. What they share is the surface ECG, so that is what aligns them: the
# mapping point's leads are slid along the study's until they agree.
#
# Alignment is by surface leads only. Intracardiac channels are what is being
# compared, so they must not decide where the comparison is made.

gm_search_rate <- 125        # Hz, enough for a QRS and quick over hours
gm_search_leads <- c("I", "II", "III", "AVR", "AVL", "AVF", paste0("V", 1:6))

#' Find a mapping point in an EP study
#'
#' Slides the mapping point's surface ECG along the study and reports where the
#' two agree best. Baseline wander is removed first, and the leads are taken
#' together, so their relative sizes count as well as their shapes.
#'
#' A regular rhythm repeats itself, so a good match is not always *the* match.
#' `runner_up` is the best agreement found anywhere else: when it is close to
#' `r`, the two places cannot be told apart from the ECG.
#'
#' @param study A `StudyCache` of the EP recording.
#' @param map_signal A `StudyCache` of the map's recordings, as `signal` in
#'   [open_map()].
#' @param map_window Samples of the mapping point in `map_signal`, as a list of
#'   `begin` and `end`.
#' @param study_window Part of the study to search. Defaults to all of it.
#' @param progress Optional function called with the fraction done.
#' @return A list with `begin`, the study sample matching the start of the
#'   mapping point; `r`, the correlation there; `runner_up`; and `leads`, the
#'   surface leads used.
#' @family compare
#' @export
locate_recording <- function(study,
                             map_signal,
                             map_window,
                             study_window = NULL,
                             progress = NULL) {
  study_window <- study_window %||% list(begin = 0, end = study@n_samples)
  leads <- gm_shared_leads(study, map_signal)
  if (nrow(leads) == 0L) {
    stop("the two recordings share no surface leads, so they cannot be aligned",
         call. = FALSE)
  }

  # a flat lead carries nothing and its rounding noise would only blur the rest
  template <- gm_read_matrix(map_signal, map_window, leads$map)
  live <- apply(template, 2L, function(v) diff(range(v)) > 0.02)
  if (!any(live)) {
    stop("the mapping point's surface leads are flat", call. = FALSE)
  }
  leads <- leads[live, , drop = FALSE]
  template <- template[, live, drop = FALSE]

  coarse_template <- gm_search_signal(template, map_signal@sample_rate)
  coarse_study <- gm_search_study(study, study_window, leads$study, progress)
  n <- nrow(coarse_template)
  if (nrow(coarse_study) <= n) {
    stop("the part of the study to search is shorter than the mapping point",
         call. = FALSE)
  }
  score <- gm_sliding_correlation(coarse_study, coarse_template)
  # then to the sample, within a few coarse steps either side
  rate <- study@sample_rate
  slack <- ceiling(3 * rate / gm_search_rate)
  resampled <- gm_resample(template, map_signal@sample_rate, rate)
  refine <- function(position) {
    guess <- round(study_window$begin + (position - 1) / gm_search_rate * rate)
    from <- max(0, guess - slack)
    to <- min(study@n_samples, guess + slack + nrow(resampled))
    raw <- gm_read_matrix(study, list(begin = from, end = to), leads$study)
    m <- min(nrow(resampled), nrow(raw) - 1L)
    fine <- gm_sliding_correlation(
      gm_flatten(raw, rate),
      gm_flatten(resampled[seq_len(m), , drop = FALSE], rate)
    )
    c(begin = from + which.max(fine) - 1, r = max(fine))
  }

  first <- which.max(score)
  found <- refine(first)
  # a different place is one at least half a mapping point away. It is refined
  # as well, so the two are judged at full resolution and the better one wins.
  elsewhere <- which(abs(seq_along(score) - first) > n / 2)
  other <- if (length(elsewhere)) {
    refine(elsewhere[[which.max(score[elsewhere])]])
  } else {
    c(begin = NA_real_, r = NA_real_)
  }
  if (isTRUE(other[["r"]] > found[["r"]])) {
    swap <- found
    found <- other
    other <- swap
  }
  list(
    begin = found[["begin"]],
    r = found[["r"]],
    runner_up = other[["r"]],
    leads = leads$label
  )
}

#' Compare a mapping point with the EP study
#'
#' Puts both recordings on the study's time axis and measures how well each
#' shared surface lead agrees, once slow baseline drift is removed. The samples
#' returned are as recorded.
#'
#' @inheritParams locate_recording
#' @param begin Study sample at which the mapping point starts, as `begin` from
#'   [locate_recording()].
#' @return A list with `sample` (study sample indices), `study` and `map`
#'   (matrices in mV, one column per channel, on those samples), and `leads`: a
#'   data frame with, for each shared lead, the correlation `r`, the
#'   `amplitude_ratio` (map over study, by standard deviation), and the
#'   `offset_ms` at which that lead alone would fit best. A lead with a poor
#'   `r` while others are good points to a swapped or loose electrode; an
#'   `amplitude_ratio` far from 1 points to a gain or unit error.
#' @family compare
#' @export
compare_recordings <- function(study, map_signal, map_window, begin) {
  rate <- study@sample_rate
  map <- gm_resample(
    gm_read_matrix(map_signal, map_window, seq_along(map_signal@channels)),
    map_signal@sample_rate, rate
  )
  begin <- round(begin)
  end <- min(begin + nrow(map), study@n_samples)
  if (begin < 0 || end - begin < 2) {
    stop("the mapping point does not lie inside the study", call. = FALSE)
  }
  map <- map[seq_len(end - begin), , drop = FALSE]
  colnames(map) <- map_signal@channels
  window <- list(begin = begin, end = end)
  signal <- gm_read_matrix(study, window, seq_along(study@channels))
  colnames(signal) <- study@channels

  leads <- gm_shared_leads(study, map_signal)
  reach <- min(round(0.02 * rate), (nrow(map) - 2) %/% 4)
  level <- gm_flatten(signal, rate)
  level_map <- gm_flatten(map, rate)
  scores <- lapply(seq_len(nrow(leads)), function(i) {
    a <- level[, leads$study[[i]]]
    b <- level_map[, leads$map[[i]]]
    # correlation is undefined on a flat line
    if (stats::sd(a) == 0 || stats::sd(b) == 0) {
      return(data.frame(lead = leads$label[[i]], r = NA_real_,
                        amplitude_ratio = NA_real_, offset_ms = NA_real_))
    }
    lags <- seq(-reach, reach)
    inner <- seq(reach + 1, length(a) - reach)
    by_lag <- vapply(lags, function(k) stats::cor(a[inner + k], b[inner]), 0)
    data.frame(
      lead = leads$label[[i]],
      r = stats::cor(a, b),
      amplitude_ratio = stats::sd(b) / stats::sd(a),
      offset_ms = lags[[which.max(by_lag)]] / rate * 1000
    )
  })
  list(
    sample = seq(begin, end - 1),
    study = signal,
    map = map,
    leads = do.call(rbind, scores)
  )
}

# The comparison as a record of its own, so everything that draws a study --
# the tracing grammar above all -- can draw a comparison too. Channels are
# prefixed with the system they came from.
gm_comparison_study <- function(comparison, study_channels, map_channels,
                                sample_rate, dir = tempfile("gram-compare-")) {
  signal <- cbind(
    comparison$study[, study_channels, drop = FALSE],
    comparison$map[, map_channels, drop = FALSE]
  )
  label <- c(paste("EP", study_channels), paste("MAP", sub("^MAP ", "", map_channels)))
  # surface leads of both systems next to each other, then the electrograms
  shared <- gm_match_leads(study_channels, map_channels)
  pairs <- as.vector(rbind(shared$study, length(study_channels) + shared$map))
  order <- c(pairs, setdiff(seq_along(label), pairs))
  gm_write_record(signal[, order, drop = FALSE], label[order], sample_rate, dir, "comparison")
}

# A small 16-bit record in millivolts
gm_write_record <- function(signal, label, sample_rate, dir, stem) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  signal[!is.finite(signal)] <- 0
  gain <- min(20000, floor(32000 / max(abs(signal), 1e-6)))
  connection <- file(file.path(dir, paste0(stem, ".dat")), "wb")
  writeBin(as.integer(round(t(signal) * gain)), connection, size = 2L, endian = "little")
  close(connection)
  writeLines(
    c(
      paste(stem, ncol(signal), format(sample_rate, digits = 12), nrow(signal)),
      sprintf("%s.dat 16 %d(0)/mV 16 0 0 0 0 %s", stem, gain, label)
    ),
    file.path(dir, paste0(stem, ".hea"))
  )
  study_cache(file.path(dir, paste0(stem, ".hea")))
}


# numerics --------------------------------------------------------------

gm_match_leads <- function(a, b) {
  at_a <- match(gm_search_leads, toupper(a))
  at_b <- match(gm_search_leads, toupper(b))
  both <- !is.na(at_a) & !is.na(at_b)
  data.frame(label = a[at_a[both]], study = at_a[both], map = at_b[both])
}

gm_shared_leads <- function(study, map_signal) {
  gm_match_leads(study@channels, map_signal@channels)
}

gm_read_matrix <- function(cache, window, channels) {
  data <- read_viewport(cache, window, channels = channels, resolution = "raw")$data
  matrix(unlist(data[, -1L], use.names = FALSE), nrow = nrow(data))
}

gm_resample <- function(m, from, to) {
  if (from == to) {
    return(m)
  }
  old <- (seq_len(nrow(m)) - 1) / from
  new <- seq(0, by = 1 / to, length.out = floor((nrow(m) - 1) / from * to) + 1L)
  apply(m, 2L, function(v) stats::approx(old, v, xout = new)$y)
}

# Moving average over n samples, holding the ends at the nearest full window
gm_moving_average <- function(v, n) {
  if (n <= 1L || length(v) <= n) {
    return(if (n <= 1L) v else rep(mean(v), length(v)))
  }
  total <- c(0, cumsum(v))
  mean <- (total[seq(n + 1L, length(total))] - total[seq_len(length(v) - n + 1L)]) / n
  lead <- (n - 1L) %/% 2L
  c(rep(mean[[1L]], lead), mean, rep(mean[[length(mean)]], n - 1L - lead))
}

# To the search rate: smooth to stop aliasing, interpolate, drop the baseline
gm_search_signal <- function(m, rate) {
  smooth <- apply(m, 2L, gm_moving_average, n = max(1L, round(rate / gm_search_rate)))
  slow <- gm_resample(smooth, rate, gm_search_rate)
  gm_flatten(slow, gm_search_rate)
}

# Take away what is slower than a beat: breathing, drift, and the difference
# between the two systems' high-pass filters
gm_flatten <- function(m, rate) {
  apply(m, 2L, function(v) v - gm_moving_average(v, round(0.6 * rate)))
}

# The same for a study that may be hours long, a few minutes at a time. Pieces
# begin on a multiple of the search step, so they join without a seam in time.
gm_search_study <- function(study, window, channels, progress = NULL) {
  rate <- study@sample_rate
  total <- floor((window$end - window$begin - 1) / rate * gm_search_rate) + 1
  chunk <- 120 * gm_search_rate
  pad <- gm_search_rate          # one second either side, for the averages
  starts <- seq(0, total - 1, by = chunk)
  pieces <- lapply(seq_along(starts), function(i) {
    if (!is.null(progress)) progress(i / length(starts))
    keep <- seq(starts[[i]], min(starts[[i]] + chunk, total) - 1)
    from <- max(0, keep[[1L]] - pad)
    to <- min(total - 1, keep[[length(keep)]] + pad)
    begin <- window$begin + from / gm_search_rate * rate
    first <- floor(begin)
    last <- min(window$end, ceiling(window$begin + to / gm_search_rate * rate) + 2)
    raw <- gm_read_matrix(study, list(begin = first, end = last), channels)
    n <- max(1L, round(rate / gm_search_rate))
    at <- (seq(from, to) / gm_search_rate * rate) + window$begin - first + 1
    slow <- apply(raw, 2L, function(v) {
      stats::approx(seq_along(v), gm_moving_average(v, n), xout = at, rule = 2)$y
    })
    matrix(gm_flatten(slow, gm_search_rate), ncol = length(channels))[keep - from + 1, , drop = FALSE]
  })
  do.call(rbind, pieces)
}

# Correlation of a template with every position along a longer signal, all
# channels taken together. Each channel is centred within the window; the
# covariances and variances are summed over channels before dividing, which is
# what makes the channels' relative sizes count.
gm_sliding_correlation <- function(x, template) {
  n <- nrow(template)
  positions <- nrow(x) - n + 1L
  size <- stats::nextn(nrow(x) + n, c(2, 3, 5))
  covariance <- numeric(positions)
  variance <- numeric(positions)
  target <- 0
  for (j in seq_len(ncol(x))) {
    v <- x[, j] - mean(x[, j])
    t <- template[, j] - mean(template[, j])
    spectrum <- stats::fft(c(v, numeric(size - length(v)))) *
      Conj(stats::fft(c(t, numeric(size - n))))
    covariance <- covariance +
      Re(stats::fft(spectrum, inverse = TRUE))[seq_len(positions)] / size
    sums <- c(0, cumsum(v))
    squares <- c(0, cumsum(v^2))
    at <- seq_len(positions)
    variance <- variance + (squares[at + n] - squares[at]) -
      (sums[at + n] - sums[at])^2 / n
    target <- target + sum(t^2)
  }
  # a stretch with no signal matches nothing, rather than dividing by nothing
  floor <- 1e-9 * max(variance, 1e-12)
  score <- covariance / sqrt(pmax(variance, floor) * target)
  score[variance <= floor] <- 0
  score
}
