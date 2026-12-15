# sweep -----------------------------------------------------------------

test_that("a sweep speed becomes a window of the seconds it draws", {
  cache <- study_cache(system.file("extdata", "bard-egm.hea", package = "gram"))
  pxPerMm <- 96 / 25.4

  # 1000 px of plot at 100 mm/s is 264.6 mm of paper, 2.646 s at 1000 Hz
  zoomed <- gm_zoom_window(cache, list(begin = 1000, end = 2000), 100, 1000, pxPerMm)
  expect_equal(zoomed$end - zoomed$begin, round(1000 / pxPerMm / 100 * cache@sample_rate))
  # the centre of the old window is the centre of the new one
  expect_equal((zoomed$begin + zoomed$end) / 2, 1500, tolerance = 1)

  # 25 mm/s wants 10.6 s of a 3.5 s record, so the whole record
  whole <- gm_zoom_window(cache, list(begin = 1000, end = 2000), 25, 1000, pxPerMm)
  expect_equal(whole, list(begin = 0, end = cache@n_samples))

  # a centre near the start is clamped to it rather than read before sample 0
  edge <- gm_zoom_window(cache, list(begin = 0, end = 100), 400, 1000, pxPerMm)
  expect_equal(edge$begin, 0)
  expect_gt(edge$end, 100)
})

test_that("the harness refuses a screen density it cannot use", {
  skip_if_not_installed("shiny")
  cache <- study_cache(system.file("extdata", "bard-egm.hea", package = "gram"))
  expect_error(gram_harness(cache, px_per_mm = 0), "px_per_mm")
  expect_error(gram_harness(cache, px_per_mm = c(3, 4)), "px_per_mm")
})
