# A small study with surface leads that never repeat, so that a cut from it has
# one right place, and a "map recording" cut from it at another rate and size
rhythm_study <- function(dir, rate = 500, seconds = 60) {
  n <- rate * seconds
  time <- (seq_len(n) - 1) / rate
  beats <- gm_with_seed(3, cumsum(stats::runif(70, 0.6, 1.1)))
  beats <- beats[beats < seconds - 0.5]
  size <- gm_with_seed(4, stats::runif(length(beats), 0.7, 1.3))
  wave <- function(delay, width) {
    rowSums(vapply(seq_along(beats), function(i) {
      size[[i]] * exp(-((time - beats[[i]] - delay) / width)^2)
    }, double(n)))
  }
  m <- cbind(II = wave(0, 0.02), V1 = -wave(0.01, 0.015) + 0.3 * wave(0.2, 0.05),
             aVF = 0.8 * wave(0.005, 0.03), `HIS d` = wave(-0.045, 0.004))
  gm_write_record(m, colnames(m), rate, file.path(dir, "study"), "study")
  list(path = file.path(dir, "study", "study.hea"), m = m, rate = rate)
}

test_that("a folder is searched for recordings and maps", {
  dir <- withr::local_tempdir()
  made <- rhythm_study(dir, seconds = 5)
  writeLines("not a study", file.path(dir, "notes.txt"))
  found <- find_studies(dir)
  expect_equal(nrow(found), 1L)
  expect_equal(found$kind, "signal")
  expect_equal(found$format, "WFDB")
  expect_error(find_studies(file.path(dir, "absent")))
})

test_that("a recording opens without a file being written beside it", {
  dir <- withr::local_tempdir()
  cache <- withr::local_tempdir()
  made <- rhythm_study(dir, seconds = 20)
  before <- list.files(dir, recursive = TRUE)
  study <- open_study(made$path, cache_dir = cache)
  expect_equal(study@channels, colnames(made$m))
  expect_equal(list.files(dir, recursive = TRUE), before)
  read <- gm_read_matrix(study, list(begin = 100, end = 200), 1:4)
  expect_equal(unname(read), unname(made$m[101:200, ]), tolerance = 1e-3)
})

test_that("a mapping recording is found where it was cut from", {
  dir <- withr::local_tempdir()
  cache <- withr::local_tempdir()
  made <- rhythm_study(dir)
  study <- open_study(made$path, cache_dir = cache)

  # 2.5 s from 31 s, at 1000 Hz and 0.8 size, with an unrelated electrogram
  cut <- made$m[31 * 500 + seq_len(1250), c("II", "V1", "aVF")]
  cut <- 0.8 * gm_resample(cut, 500, 1000)
  cut <- cbind(cut, `MAP BI` = gm_with_seed(5, stats::rnorm(nrow(cut), 0, 0.1)))
  gm_write_record(cut, colnames(cut), 1000, file.path(dir, "map"), "map")
  map <- open_study(file.path(dir, "map", "map.hea"), cache_dir = cache)
  window <- list(begin = 0, end = map@n_samples)

  found <- locate_recording(study, map, window)
  expect_equal(found$begin / 500, 31, tolerance = 0.002 / 31)
  expect_gt(found$r, 0.98)
  expect_gt(found$r - found$runner_up, 0.02)
  expect_match(gm_verdict(found, 500), "Nowhere else")

  both <- compare_recordings(study, map, begin = found$begin)
  expect_equal(nrow(both$study), nrow(both$map))
  expect_setequal(both$leads$lead, c("II", "V1", "aVF"))
  expect_equal(both$leads$amplitude_ratio, rep(0.8, 3), tolerance = 0.03)
  expect_true(all(abs(both$leads$offset_ms) <= 2))
})

# A map as open_map() gives it, cut from a study at `at` seconds. The mapping
# system's clock starts with its first recording and runs `ahead` fast.
cut_map <- function(made, dir, at, ahead = 1) {
  ids <- paste0("r", seq_along(at))
  labels <- c("A1-A2", "A2-A3", "II", "V1", "aVF", "CS1-CS2")
  for (i in seq_along(at)) {
    cut <- made$m[round(at[[i]] * made$rate) + seq_len(2.5 * made$rate), ]
    cut <- 0.8 * gm_resample(cut[, c("II", "V1", "aVF")], made$rate, 1000)
    own <- outer(seq_len(nrow(cut)) / 1000, 1:3, function(t, k) sin(2 * pi * k * 5 * t))
    gm_write_record(cbind(own[, 1:2], cut, own[, 3]), labels, 1000,
                    file.path(dir, "signals"), ids[[i]])
  }
  # two points for every recording, on electrodes of their own
  point <- paste0("p", seq_len(2 * length(at)))
  recording <- rep(ids, each = 2)
  list(map_id = "m", recordings = list(
    points = data.frame(
      point_id = point, recording_id = recording,
      path = file.path(dir, "signals", paste0(recording, ".hea")),
      sample_rate = 1000, n_samples = NA,
      study_time = rep((at - at[[1]]) * ahead, each = 2)
    ),
    traces = data.frame(point_id = point, role = "MAP BI",
                        channel = c("A1-A2", "A2-A3")),
    channels = data.frame(
      recording_id = rep(ids, each = 6), channel = labels,
      signal_kind = c("bipolar_egm", "bipolar_egm", rep("surface_ecg", 3), "reference_egm")
    )
  ))
}

test_that("a point sees its own electrodes in a shared recording", {
  dir <- withr::local_tempdir()
  map <- cut_map(rhythm_study(dir, seconds = 10), dir, at = 3)
  one <- point_signal(map, "p1")
  two <- point_signal(map, "p2")
  expect_equal(two@channels, c("MAP BI", "II", "V1", "aVF", "CS1-CS2"))
  all <- list(begin = 0, end = two@n_samples)
  time <- seq_len(two@n_samples) / 1000
  expect_equal(gm_read_matrix(one, all, 1)[, 1], sin(2 * pi * 5 * time), tolerance = 1e-3)
  expect_equal(gm_read_matrix(two, all, 1)[, 1], sin(2 * pi * 10 * time), tolerance = 1e-3)
  expect_equal(gm_read_matrix(two, all, 2), gm_read_matrix(one, all, 2))
  expect_null(point_signal(map, "absent"))
})

test_that("the clocks of a map and a study are lined up", {
  skip_if_not_installed("MESH")
  dir <- withr::local_tempdir()
  made <- rhythm_study(dir)
  study <- open_study(made$path, cache_dir = withr::local_tempdir())
  map <- cut_map(made, dir, at = c(8, 15, 21, 34, 40, 55))
  # the last recording says it was made long after the study ended
  map$recordings$points$study_time[11:12] <- 500
  clock <- align_clocks(study, map)
  expect_equal(clock$tried, 6)
  expect_equal(which(clock$used), 1:5)
  expect_equal(clock$origin, 8, tolerance = 0.002 / 8)
  found <- gm_locate_by_clock(study, map, "p7", clock)
  expect_equal(found$begin / 500, 34, tolerance = 0.002 / 34)
  expect_match(gm_verdict(found, 500), "5 of the 6 recordings")
  expect_null(gm_locate_by_clock(study, map, "p12", clock))

  # a map made at another time is placed by the patient's other maps
  apart <- cut_map(rhythm_study(file.path(dir, "b"), seconds = 20),
                   file.path(dir, "b"), at = 5)
  apart$recordings$points$study_time <- 900
  apart$recordings$points$recording_id <- "elsewhere"
  apart$recordings$channels$recording_id <- "elsewhere"
  expect_error(align_clocks(study, apart), "another EP file")
  local_mocked_bindings(gm_other_maps = function(map) list(other))
  other <- cut_map(made, dir, at = c(8, 15, 21, 34))
  expect_equal(align_clocks(study, apart)$origin, 8, tolerance = 0.002 / 8)

  other$recordings$points$study_time <- NA_real_
  map$recordings$points$study_time <- NA_real_
  expect_error(align_clocks(study, map), "does not say when")
})

test_that("maps are named with the chamber and rhythm their name leaves out", {
  index <- data.frame(name = c("1-LV", "2-RV", "3"), chamber = c("LV", "RV", NA),
                      rhythm = c("PVC", NA, "SR"))
  expect_equal(gm_map_names(index), c("1-LV (PVC)", "2-RV", "3 (SR)"))
  expect_equal(gm_map_names(index["name"]), index$name)
})

test_that("recordings with no lead in common are refused", {
  dir <- withr::local_tempdir()
  cache <- withr::local_tempdir()
  study <- open_study(rhythm_study(dir, seconds = 10)$path, cache_dir = cache)
  gm_write_record(cbind(X = sin(1:2500)), "MAP BI", 1000, file.path(dir, "m"), "m")
  map <- open_study(file.path(dir, "m", "m.hea"), cache_dir = cache)
  expect_error(locate_recording(study, map, list(begin = 0, end = 2500)), "lead")
})

test_that("an ambiguous or poor match is described as one", {
  expect_match(gm_verdict(list(begin = 0, r = 0.99, runner_up = 0.985), 1000), "another place")
  expect_match(gm_verdict(list(begin = 0, r = 0.5, runner_up = 0.2), 1000), "No convincing")
})

test_that("a map is drawn with its points selectable", {
  skip_if_not_installed("plotly")
  map <- list(map_id = "m", shell = list(
    vertices = rbind(c(0, 0, 0), c(10, 0, 0), c(0, 10, 0), c(0, 0, 10)),
    faces = rbind(c(1, 2, 3), c(1, 2, 4), c(1, 3, 4), c(2, 3, 4)),
    fields = list(bipolar_voltage = c(0.2, 1, NA, 3)),
    points = data.frame(point_id = c("a", "b"), vendor_point_id = c("1", "2"),
                        x = c(10, 0), y = c(0, 10), z = 0, nearest_vertex = 2:3),
    lesions = NULL
  ))
  traces <- plotly::plotly_build(plot_map(map, selected = "b"))$x$data
  names <- vapply(traces, function(t) t$name %||% "", "")
  expect_true(all(c("Mapping points", "Selected") %in% names))
  expect_equal(as.character(traces[[match("Mapping points", names)]]$customdata), c("a", "b"))
  expect_equal(gm_map_ramp(c(0.2, NA, 3), c(0.5, 1.5)), c("#D7191C", gm_map_blank, "#7B3294"))
  expect_error(plot_map(map, limits = c(2, 1)), "increasing")
})

write_text_export <- function(dir, name, values, labels, bard = FALSE) {
  # binary, or Windows turns the line ends into \r\r\n
  write_crlf <- function(lines, file) {
    connection <- file(file, "wb")
    on.exit(close(connection))
    writeLines(lines, connection, sep = "\r\n")
  }
  rows <- apply(values, 1, function(row) {
    if (bard) paste(row, collapse = ",") else paste0(paste(sprintf("%.3f", row), collapse = " "), " ")
  })
  txt <- file.path(dir, paste0(name, ".txt"))
  if (bard) {
    head <- c(
      "[Header]", "File Type: 1", "Version: 2",
      paste("Channels exported:", length(labels)),
      paste("Samples per channel:", nrow(values)),
      "Start time:  8:05:06", "End time:  8:05:07", "Ch. Info. Pointer: 320",
      "Stamp Data: C", "Mux format: 0", "Mux Block Size: ", "Data Format 1",
      "Sample Rate: 1000Hz",
      unlist(lapply(seq_along(labels), function(i) c(
        paste("Channel #:  ", i), paste("Label:", labels[[i]]), "Range: 5mv ",
        "Low: .05Hz", "High: 100Hz", "Sample rate: 1000Hz", "Color: FFFFFF",
        "Scale: -7"
      ))),
      "[Data]"
    )
    write_crlf(c(head, rows), txt)
  } else {
    write_crlf(rows, txt)
    write_crlf(c(
      "Patient : FAKE", "Description = none", "Date : 1/1/2000",
      paste("Number of Channel =", length(labels), ""),
      paste("Points for Each Channel =", nrow(values), ""),
      "Data Sampling Rate = 977 points/second ",
      "Start Time = 1/01/2000 8:05:06 AM ", "Stop Time = 1/01/2000 8:05:07 AM ",
      "Units: mmHg for pressure and mV for all others ",
      "Channel Number  Channel Label",
      sprintf("%-15d%s", seq_along(labels), labels)
    ), file.path(dir, paste0(name, ".inf")))
  }
  txt
}

test_that("a CardioLab export keeps its millivolts and its pressures", {
  dir <- withr::local_tempdir()
  time <- seq_len(700)
  # the pressure only leaves the range of an electrogram part of the way in
  values <- cbind(0.1 * sin(time / 9), 2 * cos(time / 9),
                  ifelse(time < 400, 5, 120.5), 0.3 * sin(time / 5))
  path <- write_text_export(dir, "case", values, c("II", "ABL d", "ART", "CS 1-2"))
  home <- withr::local_tempdir()
  gm_convert_text(path, "CardioLab", "case", home, function(...) NULL, chunk = 150L)
  study <- study_cache(file.path(home, "case.hea"))
  expect_equal(study@n_samples, 700)
  expect_equal(study@sample_rate, 977)
  expect_equal(study@units, c("mV", "mV", "mmHg", "mV"))
  read <- gm_read_matrix(study, list(begin = 0, end = 700), 1:4)
  expect_equal(unname(read), round(values, 3), tolerance = 1e-6)

  expect_equal(find_studies(dir)$format, "CardioLab")
  expect_equal(open_study(path, cache_dir = withr::local_tempdir())@n_samples, 700)
})

test_that("a LabSystem Pro export is read in counts of its range", {
  dir <- withr::local_tempdir()
  counts <- cbind(round(3000 * sin(seq_len(500) / 9)), rep(c(32767, -32768), 250))
  path <- write_text_export(dir, "case", counts, c("II", "HIS d"), bard = TRUE)
  study <- open_study(path, cache_dir = withr::local_tempdir())
  expect_equal(study@sample_rate, 1000)
  read <- gm_read_matrix(study, list(begin = 0, end = 500), 1:2)
  expect_equal(unname(read), counts * 5 / 32768, tolerance = 1e-6)
})

test_that("a zipped mapping export is listed until it is unpacked", {
  skip_if_not_installed("MESH")
  skip_if(!nzchar(Sys.which("zip")), "no zip program")
  dir <- withr::local_tempdir()
  source <- withr::local_tempdir()
  file.create(file.path(source, c("Study.xml", "1-LV_car.txt", "1-LV.mesh")))
  withr::with_dir(source, utils::zip(
    file.path(dir, "case.zip"), list.files(), flags = "-q", zip = Sys.which("zip")
  ))
  withr::with_dir(source, utils::zip(
    file.path(dir, "other.zip"), "Study.xml", flags = "-q", zip = Sys.which("zip")
  ))
  found <- find_studies(dir)
  expect_equal(found$name, "case.zip")
  expect_equal(found$format, "CARTO 3")
  dir.create(file.path(dir, "case"))
  expect_equal(nrow(find_studies(dir)), 0L)
})

test_that("the app sends a map once and can address its parts", {
  skip_if_not_installed("plotly")
  map <- list(map_id = "m", shell = list(
    vertices = rbind(c(0, 0, 0), c(10, 0, 0), c(0, 10, 0), c(0, 0, 10)),
    faces = rbind(c(1, 2, 3), c(1, 2, 4)),
    fields = data.frame(bipolar_voltage = c(0.2, 1, 2, NA)),
    points = data.frame(point_id = c("a", "b"), vendor_point_id = 1:2,
                        x = c(10, 0), y = c(0, 10), z = 0),
    lesions = data.frame(x = 1, y = 1, z = 1)
  ))
  widget <- gm_map_widget(plot_map(map, lesions = FALSE))
  expect_equal(
    gm_map_traces(widget),
    c(surface = 0L, points = 1L, rejected = 2L, lesions = 3L, selected = 4L,
      scale = 5L)
  )
  # with nothing chosen the mark is there, ready, but not shown
  expect_false(widget$x$data[[5]]$visible)
  expect_false(widget$x$data[[4]]$visible)
  expect_false(widget$x$data[[3]]$visible)
  expect_null(widget$x$attrs)
  # the mark moves to exactly where the point is drawn
  mark <- gm_map_mark(map, "b")
  expect_equal(mark$y, widget$x$data[[2]]$y[[2]])
  expect_null(gm_map_mark(map, "zz"))
})

test_that("the sliders start from the vendor's map and recolour it when moved", {
  skip_if_not_installed("MESH")
  shell <- list(
    vertices = rbind(c(0, 0, 0), c(10, 0, 0), c(0, 10, 0), c(0, 0, 10)),
    faces = rbind(c(1, 2, 3), c(1, 2, 4), c(1, 3, 4), c(2, 3, 4)),
    fields = data.frame(bipolar_voltage = c(5, 5, 5, 5), other = 1),
    points = data.frame(
      point_id = c("a", "b", "c"), vendor_point_id = 1:3,
      x = c(0, 10, 0), y = c(0, 0, 10), z = 0,
      signed_distance = c(-1, 2, -12), bipolar_voltage = c(1, 2, 3),
      vendor_displayed = TRUE, vendor_used = c(TRUE, TRUE, FALSE)
    ),
    filters = data.frame(
      filter_id = c("interior_projection_distance",
                    "exterior_projection_distance", "interpolation_distance"),
      value = c(7, 7, 4), active = TRUE
    )
  )
  start <- gm_choice_start(shell)
  expect_equal(start$inside, 7)
  expect_equal(start$most, c(inside = 12, outside = 7))
  opened <- gm_choice_apply(shell, start, "bipolar_voltage")
  expect_equal(opened$accepted, c(TRUE, TRUE, FALSE))
  # the point values colour the shell from the start, not the vendor's fives
  expect_equal(opened$values, c(1, 2, NA, NA))
  expect_match(gm_choice_note(shell, opened, "bipolar_voltage"),
               "2 of 3 points used. Colors are calculated", fixed = TRUE)
  start$vendor_colors <- TRUE
  vendor <- gm_choice_apply(shell, start, "bipolar_voltage")
  expect_equal(vendor$values, rep(5, 4))
  expect_match(gm_choice_note(shell, vendor, "bipolar_voltage"), "the vendor's")
  start$vendor_colors <- FALSE

  start$inside <- 12
  start$outside <- 1
  moved <- gm_choice_apply(shell, start, "bipolar_voltage")
  expect_equal(moved$accepted, c(TRUE, FALSE, TRUE))
  expect_equal(moved$values, c(1, NA, 3, NA))
  start$reach <- 100
  expect_false(anyNA(gm_choice_apply(shell, start, "bipolar_voltage")$values))
  # a colour the points know nothing of can only be the vendor's
  other <- gm_choice_apply(shell, start, "other")
  expect_equal(other$values, rep(1, 4))
  expect_match(gm_choice_note(shell, other, "other"), "no value for this color")
  # a value only the points have can colour the shell too
  shell$points$lat <- c(-10, 0, 10)
  expect_equal(gm_map_fields(shell), c("bipolar_voltage", "lat", "other"))
  expect_equal(gm_map_values(shell, "lat")$values, c(-10, 0, 10, NA))

  # a decision by hand holds against the limits, and is counted
  shell$points$decision <- c("reject", NA, "accept")
  by_hand <- gm_choice_apply(shell, gm_choice_start(shell), "bipolar_voltage")
  expect_equal(by_hand$accepted, c(FALSE, TRUE, TRUE))
  expect_match(gm_choice_note(shell, by_hand, "bipolar_voltage"),
               "By hand: 1 accepted, 1 rejected.", fixed = TRUE)
  shell$points$decision <- NULL

  # an export that records no choice opens with every point
  shell$filters <- NULL
  shell$points$vendor_used <- NULL
  start <- gm_choice_start(shell)
  expect_equal(c(start$inside, start$outside, start$spacing), c(12, 2, 0))
  expect_true(all(gm_choice_apply(shell, start, "bipolar_voltage")$accepted))
})

test_that("the parts cut from a shell are drawn only when asked for", {
  skip_if_not_installed("plotly")
  map <- list(map_id = "m", shell = list(
    vertices = rbind(c(0, 0, 0), c(10, 0, 0), c(0, 10, 0), c(0, 0, 10)),
    faces = rbind(c(1, 2, 3), c(1, 2, 4)),
    fields = data.frame(bipolar_voltage = c(0.2, 1, 2, NA)),
    points = data.frame(point_id = "a", vendor_point_id = 1, x = 10, y = 0, z = 0),
    lesions = NULL,
    cut = list(vertices = rbind(c(0, 0, 0), c(0, 10, 0), c(0, 0, 10)),
               faces = rbind(1:3))
  ))
  widget <- gm_map_widget(plot_map(map))
  at <- gm_map_traces(widget)[["cut"]] + 1L
  expect_false(widget$x$data[[at]]$visible)
  widget <- gm_map_widget(plot_map(map, cut = TRUE))
  expect_true(widget$x$data[[at]]$visible)
})
