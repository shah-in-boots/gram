#' Save a tracing to share
#'
#' `.html` gives a page that plays the tracing step by step in any browser,
#' with nothing to install and no network. `.svg` gives the finished picture
#' for print, with every mark that was not cleared.
#'
#' The file holds the signal that is drawn. Check that channel names, labels,
#' and captions carry nothing that identifies a patient before sharing it.
#'
#' @param x A `Tracing`.
#' @param file Path ending in `.html` or `.svg`.
#' @param title Page title, for `.html`.
#' @return `file`, invisibly.
#' @family tracing
#' @export
save_tracing <- function(x, file, title = "Electrogram") {
  stopifnot(S7::S7_inherits(x, Tracing))
  asset <- function(...) {
    path <- system.file("htmlwidgets", "lib", ..., package = "gram")
    paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }
  extension <- tolower(tools::file_ext(file))
  text <- switch(
    extension,
    svg = tr_static_svg(x, asset("gram", "gram-tracing.css")),
    html = {
      config <- jsonlite::toJSON(
        list(
          spec = tracing_spec(x), autoplay = TRUE, controls = TRUE,
          start = "beginning"
        ),
        auto_unbox = TRUE, digits = NA, null = "null"
      )
      # "</script>" in a label must not end the script it is written in
      config <- gsub("</", "<\\/", config, fixed = TRUE)
      paste0(
        '<!DOCTYPE html>\n<html lang="en"><head><meta charset="utf-8">',
        '<meta name="viewport" content="width=device-width, initial-scale=1">',
        "<title>", gm_escape_xml(title), "</title><style>",
        "html,body{margin:0;height:100%}#tracing{box-sizing:border-box;",
        "height:100vh!important;padding:16px}", asset("gram", "gram-tracing.css"),
        '</style></head><body><div id="tracing"></div><script>',
        asset("anime", "anime.umd.min.js"), "</script><script>",
        asset("gram", "gram-anim.js"), "</script><script>",
        'var el=document.getElementById("tracing");GRAMAnim.create(el,', config,
        ");el.focus();</script></body></html>"
      )
    },
    stop("`file` must end in .html or .svg", call. = FALSE)
  )
  connection <- file(file, "wb")
  on.exit(close(connection))
  writeLines(enc2utf8(text), connection, useBytes = TRUE)
  invisible(file)
}

# The finished picture without a browser: the marks that clear_marks() took
# away are dropped, the rest are shown, and the custom properties are written
# out, because print tools do not resolve them.
tr_static_svg <- function(x, css) {
  types <- vapply(x@ops, `[[`, "", "type")
  cleared <- which(types == "clear")
  if (length(cleared)) {
    x@ops <- x@ops[-seq_len(max(cleared))]
  }
  spec <- tracing_spec(x)

  declared <- regmatches(css, gregexpr("--gram-[a-z]+: #[0-9a-f]+", css))[[1]]
  for (entry in strsplit(declared, ": ", fixed = TRUE)) {
    css <- gsub(paste0("var(", entry[[1]], ")"), entry[[2]], css, fixed = TRUE)
  }
  css <- gsub("opacity: 0;", "opacity: 1;", css, fixed = TRUE)
  head <- paste0('viewBox="0 0 ', spec$width, " ", spec$height, '"')
  svg <- sub(
    head,
    paste0(head, ' width="', spec$width, '" height="', spec$height, '"'),
    spec$svg, fixed = TRUE
  )
  sub("><defs>", paste0("><style>", css, "</style><defs>"), svg, fixed = TRUE)
}
