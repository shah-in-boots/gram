stepped <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  time <- (0:999) / 1000
  m <- cbind(II = sin(2 * pi * 2 * time), `HIS d` = cos(2 * pi * 3 * time))
  gm_write_record(m, colnames(m), 1000, dir, "s")
  study <- open_study(file.path(dir, "s.hea"), cache_dir = file.path(dir, "cache"))
  eval_tracing(paste(
    "tracing(begin = '00:00:00', interval = '1000 ms', channels = c('II', 'HIS d')) |>",
    "reveal() |> pause() |>",
    "add_caliper(at(200, 'HIS d'), at(255, 'HIS d')) |>",
    "add_label(at(200, 'HIS d'), 'H') |> highlight(300, 400) |> pause() |>",
    "zoom(150, 350, channels = 'HIS d') |> focus('HIS d') |> caption('The His') |>",
    "pause() |> clear_marks() |> zoom()"
  ), study)
}

test_that("a caliper measures its own interval", {
  spec <- tracing_spec(stepped())
  expect_match(spec$svg, "55 ms", fixed = TRUE)
})

test_that("steps, camera and focus reach the player", {
  spec <- tracing_spec(stepped())
  types <- vapply(spec$ops, `[[`, "", "type")
  expect_equal(sum(types == "pause"), 3L)
  zooms <- spec$ops[types == "zoom"]
  close <- unlist(zooms[[1L]]$box)
  # same proportions as the whole picture, holding the span asked for
  expect_equal(close[[3L]] / close[[4L]], spec$width / spec$height, tolerance = 0.01)
  expect_lte(close[[1L]], 150.5)
  expect_gte(close[[1L]] + close[[3L]], 350)
  expect_equal(unlist(zooms[[2L]]$box), c(0, 0, spec$width, spec$height))
  expect_equal(as.integer(spec$ops[types == "focus"][[1L]]$lanes), 1L)
})

test_that("a tracing is saved as one file that needs nothing else", {
  dir <- withr::local_tempdir()
  page <- file.path(dir, "a.html")
  save_tracing(stepped(), page)
  html <- paste(readLines(page, warn = FALSE), collapse = "\n")
  expect_equal(list.files(dir), "a.html")
  expect_no_match(html, "<script[^>]+src=")
  save_tracing(stepped(), file.path(dir, "a.svg"))
  expect_no_error(xml <- readLines(file.path(dir, "a.svg"), warn = FALSE))
  expect_match(xml[[1L]], "<svg|<\\?xml")
})
