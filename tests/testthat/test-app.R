test_that("times are read the way a reader types them", {
  expect_equal(gm_parse_clock("90"), 90)
  expect_equal(gm_parse_clock("1:30"), 90)
  expect_equal(gm_parse_clock(" 1:02:30.5 "), 3750.5)
  expect_null(gm_parse_clock("noon"))
  expect_null(gm_parse_clock(""))
})

test_that("undo takes back one verb and leaves other text alone", {
  script <- "tracing(begin = 0) |>\n  reveal() |>\n  add_label(at(5, \"A |> B\"), \"x |> y\")"
  once <- gm_drop_last(script)
  expect_equal(once, "tracing(begin = 0) |>\n  reveal()")
  expect_equal(gm_drop_last(gm_drop_last(once)), "tracing(begin = 0)")
  expect_equal(gm_drop_last("tracing( |>"), "tracing( |>")
})

test_that("clicks become script lines that parse", {
  a <- list(sample = 100000, channel = "HIS \"d\"")
  b <- list(sample = 200, channel = "CS 1,2")
  for (tool in names(gm_tools)) {
    line <- gm_tool_line(tool, a, b, "HV")
    expect_no_error(parse(text = line))
    expect_false(grepl("e+", line, fixed = TRUE))
  }
  expect_null(gm_tool_line("add_label", NULL, b, ""))
})

test_that("the signal check names flat and lossy channels", {
  y <- sin(seq(0, 20, length.out = 1000))
  check <- gm_check_signal(list(
    list(label = "good", y = y), list(label = "flat", y = rep(0, 1000)),
    list(label = "coarse", y = round(y)), list(label = "clipped", y = pmin(y, 0.5) + 0)
  ))
  expect_equal(check$Note[[1L]], "")
  expect_equal(check$Note[[2L]], "Flat")
  expect_match(check$Note[[3L]], "3 distinct values")
})

test_that("the app is built and its server starts with nothing open", {
  skip_if_not_installed("bslib")
  skip_if_not_installed("plotly")
  app <- gram_app(withr::local_tempdir(), cache_dir = withr::local_tempdir())
  expect_s3_class(app, "shiny.appobj")
  shiny::testServer(app, {
    session$setInputs(tab = "Library", `library-dir` = tempdir())
    expect_null(opened$study())
    expect_null(opened$map())
  })
})
