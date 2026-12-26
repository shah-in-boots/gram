# A Tracing becomes SVG in a browser. tracing_spec() compiles the object to
# markup and an animation timeline; the widget at the end of this file ships
# both. Everything between is geometry and markup helpers. This is the
# presentation path -- static, print-faithful -- not a render backend in the
# gm_get_backend() sense, which is why it does not sit beside backend-uplot.R.

svgWidth <- 1000     # user units across the window
svgLane <- 120       # user units per channel lane
svgAmplitude <- 0.38 # share of a lane the trace may use, each direction


#' Compile a tracing to SVG and a timeline spec
#'
#' @param x A `Tracing`.
#' @return A list with `version`, `width`, `height`, `svg`, and `ops`.
#' @family tracing
#' @keywords internal
#' @export
tracing_spec <- function(x) {
  stopifnot(S7::S7_inherits(x, Tracing))

  height <- svgLane * length(x@channels)
  geom <- tr_geometry(x)

  # bands lie under the traces, every other mark over them
  under <- character()
  parts <- character()

  ops <- list()
  arrows <- 0L
  marks <- 0L
  others <- 0L

  for (op in x@ops) {
    if (op$type == "reveal") {
      ops <- c(ops, list(list(
        type = "reveal",
        targets = ".gram-trace",
        duration = op$duration,
        stagger = op$stagger
      )))
    } else if (op$type == "arrow") {
      arrows <- arrows + 1L
      id <- paste0("gram-arrow-", arrows)
      parts <- c(parts, tr_svg_arrow(x, geom, op, id))
      ops <- c(ops, list(list(
        type = "arrow",
        targets = paste0("#", id),
        label = if (is.null(op$label)) NULL else paste0("#", id, "-label"),
        duration = op$duration
      )))
    } else if (op$type == "emphasize") {
      marks <- marks + 1L
      id <- paste0("gram-emph-", marks)
      parts <- c(parts, tr_svg_emphasis(x, geom, op, id))
      ops <- c(ops, list(list(
        type = "emphasize",
        targets = paste0("#", id),
        label = if (is.null(op$label)) NULL else paste0("#", id, "-label"),
        duration = op$duration
      )))
    } else if (op$type == "label") {
      others <- others + 1L
      id <- paste0("gram-label-", others)
      parts <- c(parts, tr_svg_label(x, geom, op, id))
      ops <- c(ops, list(list(
        type = "label", targets = paste0("#", id), duration = op$duration
      )))
    } else if (op$type == "caliper") {
      others <- others + 1L
      id <- paste0("gram-caliper-", others)
      parts <- c(parts, tr_svg_caliper(x, geom, op, id))
      ops <- c(ops, list(list(
        type = "caliper", targets = paste0("#", id),
        label = paste0("#", id, "-label"), duration = op$duration
      )))
    } else if (op$type == "highlight") {
      others <- others + 1L
      id <- paste0("gram-band-", others)
      under <- c(under, tr_svg_band(x, geom, op, id))
      ops <- c(ops, list(list(
        type = "highlight", targets = paste0("#", id), duration = op$duration
      )))
    } else if (op$type == "focus") {
      ops <- c(ops, list(list(
        type = "focus",
        lanes = I(match(op$channels, x@channels) - 1L),
        duration = op$duration
      )))
    } else if (op$type == "zoom") {
      ops <- c(ops, list(list(
        type = "zoom", box = I(tr_camera_box(x, geom, op, height)),
        duration = op$duration
      )))
    } else if (op$type == "caption") {
      ops <- c(ops, list(list(
        type = "caption", text = op$text, duration = op$duration
      )))
    } else if (op$type %in% c("clear", "pause")) {
      ops <- c(ops, list(op))
    }
  }

  parts <- c(
    tr_svg_defs(),
    under,
    tr_svg_lanes(x, geom),
    tr_svg_traces(x, geom),
    tr_svg_scale_bar(x, height),
    parts
  )

  list(
    version = tracingSpecVersion,
    width = svgWidth,
    height = height,
    # what the browser needs to turn a click back into a sample on a channel
    begin = min(x@samples),
    end = max(x@samples),
    lane = svgLane,
    channels = I(x@channels),
    svg = paste0(
      '<svg xmlns="http://www.w3.org/2000/svg" class="gram-tracing" ',
      'viewBox="0 0 ', svgWidth, ' ', height, '" ',
      'preserveAspectRatio="xMidYMid meet">',
      paste(parts, collapse = ""),
      "</svg>"
    ),
    ops = ops
  )
}


# geometry --------------------------------------------------------------

# per-channel scaling and the sample -> x mapping, computed once
tr_geometry <- function(x) {
  span <- range(x@samples)
  width <- span[[2L]] - span[[1L]]
  if (width <= 0) width <- 1

  scales <- lapply(x@channels, function(channel) {
    v <- x@values[[channel]]
    centre <- stats::median(v, na.rm = TRUE)
    reach <- max(abs(v - centre), na.rm = TRUE)
    if (!is.finite(reach) || reach == 0) reach <- 1
    list(centre = centre, reach = reach)
  })
  names(scales) <- x@channels

  list(sample0 = span[[1L]], width = width, scales = scales)
}

tr_geom_x <- function(geom, sample) {
  (sample - geom$sample0) / geom$width * svgWidth
}

tr_geom_baseline <- function(x, channel) {
  which(x@channels == channel)[[1L]] * svgLane - svgLane / 2
}

tr_geom_y <- function(x, geom, channel, value) {
  scale <- geom$scales[[channel]]
  tr_geom_baseline(x, channel) -
    (value - scale$centre) / scale$reach * (svgLane * svgAmplitude)
}

# value on a channel at the sample nearest the reference
tr_value_at <- function(x, ref) {
  i <- which.min(abs(x@samples - ref$sample))
  x@values[[ref$channel]][[i]]
}

# point (x, y) for a resolved reference
tr_point_at <- function(x, geom, ref) {
  c(
    tr_geom_x(geom, ref$sample),
    tr_geom_y(x, geom, ref$channel, tr_value_at(x, ref))
  )
}


# markup ----------------------------------------------------------------

tr_svg_defs <- function() {
  paste0(
    '<defs><marker id="gram-head" viewBox="0 0 10 10" refX="9" refY="5" ',
    'markerWidth="5" markerHeight="5" orient="auto-start-reverse">',
    '<path d="M 0 0 L 10 5 L 0 10 z" class="gram-head"/>',
    "</marker></defs>"
  )
}

tr_svg_lanes <- function(x, geom) {
  lanes <- vapply(x@channels, function(channel) {
    y <- tr_geom_baseline(x, channel)
    paste0(
      '<g class="gram-lane"><line class="gram-baseline" x1="0" y1="', gm_format_number(y),
      '" x2="', svgWidth, '" y2="', gm_format_number(y), '"/>',
      '<text class="gram-channel" x="8" y="', gm_format_number(y - svgLane * 0.32), '">',
      gm_escape_xml(channel), "</text></g>"
    )
  }, character(1))

  paste0('<g class="gram-lanes">', paste(lanes, collapse = ""), "</g>")
}

tr_svg_traces <- function(x, geom) {
  paths <- vapply(x@channels, function(channel) {
    xs <- tr_geom_x(geom, x@samples)
    ys <- tr_geom_y(x, geom, channel, x@values[[channel]])
    paste0(
      '<path class="gram-trace" data-channel="', gm_escape_xml(channel),
      '" stroke="', gm_channel_color(channel), '" d="',
      gm_format_path(xs, ys), '"/>'
    )
  }, character(1))

  paste0('<g class="gram-traces">', paste(paths, collapse = ""), "</g>")
}

tr_svg_arrow <- function(x, geom, op, id) {
  from <- tr_point_at(x, geom, op$from)
  to <- tr_point_at(x, geom, op$to)

  # bow the path away from the lanes it spans so it stays readable
  mx <- (from[[1L]] + to[[1L]]) / 2
  my <- (from[[2L]] + to[[2L]]) / 2
  bow <- max(svgLane * 0.35, abs(to[[2L]] - from[[2L]]) * 0.22)

  markup <- paste0(
    '<path class="gram-arrow" id="', id, '" marker-end="url(#gram-head)" ',
    'd="M ', gm_format_number(from[[1L]]), " ", gm_format_number(from[[2L]]),
    " Q ", gm_format_number(mx), " ", gm_format_number(my - bow),
    " ", gm_format_number(to[[1L]]), " ", gm_format_number(to[[2L]]), '"/>'
  )

  if (!is.null(op$label)) {
    markup <- paste0(
      markup,
      '<text class="gram-label" id="', id, '-label" ',
      'x="', gm_format_number(mx), '" y="', gm_format_number(my - bow - 8), '">',
      gm_escape_xml(op$label), "</text>"
    )
  }
  markup
}

tr_svg_emphasis <- function(x, geom, op, id) {
  pt <- tr_point_at(x, geom, op$target)
  markup <- paste0(
    '<circle class="gram-emph" id="', id, '" cx="', gm_format_number(pt[[1L]]),
    '" cy="', gm_format_number(pt[[2L]]), '" r="', gm_format_number(svgLane * 0.16), '"/>'
  )

  if (!is.null(op$label)) {
    markup <- paste0(
      markup,
      '<text class="gram-label" id="', id, '-label" ',
      'x="', gm_format_number(pt[[1L]]), '" y="', gm_format_number(pt[[2L]] - svgLane * 0.24), '">',
      gm_escape_xml(op$label), "</text>"
    )
  }
  markup
}

tr_svg_label <- function(x, geom, op, id) {
  pt <- tr_point_at(x, geom, op$target)
  # above the deflection, but never out of the top of the picture
  y <- max(pt[[2L]] - 12, 18)
  paste0(
    '<g class="gram-tag" id="', id, '">',
    '<circle cx="', gm_format_number(pt[[1L]]), '" cy="',
    gm_format_number(pt[[2L]]), '" r="3"/>',
    '<text x="', gm_format_number(pt[[1L]]), '" y="', gm_format_number(y), '">',
    gm_escape_xml(op$label), "</text></g>"
  )
}

# One path: down the first leg, across the bar, up the second, so it draws on
# in the order a hand would
tr_svg_caliper <- function(x, geom, op, id) {
  from <- tr_point_at(x, geom, op$from)
  to <- tr_point_at(x, geom, op$to)
  bar <- if (identical(op$from$channel, op$to$channel)) {
    tr_geom_baseline(x, op$from$channel) + svgLane * 0.42
  } else {
    (tr_geom_baseline(x, op$from$channel) + tr_geom_baseline(x, op$to$channel)) / 2
  }
  middle <- (from[[1L]] + to[[1L]]) / 2
  n <- gm_format_number
  paste0(
    '<path class="gram-caliper" id="', id, '" d="M ',
    n(from[[1L]]), " ", n(from[[2L]]), " L ", n(from[[1L]]), " ", n(bar),
    " L ", n(to[[1L]]), " ", n(bar), " L ", n(to[[1L]]), " ", n(to[[2L]]), '"/>',
    '<text class="gram-label gram-measure" id="', id, '-label" x="', n(middle),
    '" y="', n(bar - 5), '">', gm_escape_xml(op$label), "</text>"
  )
}

tr_svg_band <- function(x, geom, op, id) {
  left <- tr_geom_x(geom, op$from)
  width <- tr_geom_x(geom, op$to) - left
  tops <- vapply(op$channels, function(channel) {
    tr_geom_baseline(x, channel) - svgLane / 2
  }, double(1))
  # one rectangle per lane, so channels that are not neighbours can share one
  boxes <- paste0(
    '<rect x="', gm_format_number(left), '" y="', gm_format_number(tops),
    '" width="', gm_format_number(width), '" height="', svgLane, '"/>',
    collapse = ""
  )
  label <- if (is.null(op$label)) "" else {
    paste0(
      '<text x="', gm_format_number(left + width / 2), '" y="',
      gm_format_number(min(tops) + 16), '">', gm_escape_xml(op$label), "</text>"
    )
  }
  paste0('<g class="gram-band" id="', id, '">', boxes, label, "</g>")
}

# The time scale: the longest round duration that fits in a fifth of the window
tr_svg_scale_bar <- function(x, height) {
  seconds <- diff(range(x@samples)) / x@sample_rate
  if (seconds <= 0) {
    return(character())
  }
  steps <- c(1, 2, 5, 10, 20, 50, 100, 200, 500, 1000, 2000, 5000, 10000)
  fits <- steps[steps <= seconds * 1000 / 5]
  ms <- if (length(fits)) max(fits) else steps[[1L]]
  length <- ms / 1000 / seconds * svgWidth
  right <- svgWidth - 12
  y <- height - 8
  n <- gm_format_number
  paste0(
    '<g class="gram-scale"><path d="M ', n(right - length), " ", n(y - 5),
    " V ", n(y), " H ", n(right), " V ", n(y - 5), '"/>',
    '<text x="', n(right - length / 2), '" y="', n(y - 7), '">', ms,
    " ms</text></g>"
  )
}

# The smallest box holding the span and the lanes that has the proportions of
# the whole picture, kept inside it
tr_camera_box <- function(x, geom, op, height) {
  edges <- tr_geom_x(geom, c(op$from, op$to))
  lanes <- vapply(op$channels, tr_geom_baseline, double(1), x = x)
  top <- min(lanes) - svgLane / 2
  bottom <- max(lanes) + svgLane / 2
  share <- min(1, max(diff(edges) / svgWidth, (bottom - top) / height))
  w <- svgWidth * share
  h <- height * share
  left <- min(max(mean(edges) - w / 2, 0), svgWidth - w)
  upper <- min(max((top + bottom) / 2 - h / 2, 0), height - h)
  unname(round(c(left, upper, w, h), 2))
}


# helpers ---------------------------------------------------------------

# two decimals is below one screen pixel at any sane render size and
# keeps the path payload small
gm_format_number <- function(v) {
  formatC(v, format = "f", digits = 2, drop0trailing = TRUE)
}

gm_format_path <- function(xs, ys) {
  paste0("M ", paste0(gm_format_number(xs), " ", gm_format_number(ys), collapse = " L "))
}

gm_escape_xml <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  text <- gsub(">", "&gt;", text, fixed = TRUE)
  gsub('"', "&quot;", text, fixed = TRUE)
}


# widget ---------------------------------------------------------------

#' Render a tracing as an animated SVG widget
#'
#' Compiles the tracing with [tracing_spec()] and hands the markup and the
#' timeline to the browser.
#'
#' @param x A `Tracing`.
#' @param autoplay Whether the first step runs on load.
#' @param controls Whether the step and playback buttons are shown.
#' @param start Show the tracing from its `"beginning"`, or its finished state,
#'   `"end"`. Editing a script is easier against the finished state.
#' @param width,height Optional widget dimensions.
#' @param elementId Optional HTML element id.
#' @return An `htmlwidget`.
#' @family tracing
#' @keywords internal
#' @export
gram_tracing <- function(x,
                        autoplay = TRUE,
                        controls = TRUE,
                        start = c("beginning", "end"),
                        width = NULL,
                        height = NULL,
                        elementId = NULL) {
  spec <- tracing_spec(x)
  start <- match.arg(start)

  htmlwidgets::createWidget(
    name = "gram_tracing",
    list(
      spec = spec,
      autoplay = isTRUE(autoplay),
      controls = isTRUE(controls),
      start = start
    ),
    width = width,
    height = height,
    package = "gram",
    elementId = elementId,
    sizingPolicy = htmlwidgets::sizingPolicy(
      browser.fill = TRUE,
      viewer.fill = TRUE
    )
  )
}

#' Shiny output binding for a tracing
#'
#' @param outputId Output variable to read from.
#' @param width,height Valid CSS dimensions.
#' @return A Shiny widget output element.
#' @family widgets
#' @keywords internal
#' @export
gram_tracingOutput <- function(outputId, width = "100%", height = "400px") {
  htmlwidgets::shinyWidgetOutput(
    outputId, "gram_tracing", width, height, package = "gram"
  )
}

#' Shiny render function for a tracing
#'
#' @param expr Expression that produces a [gram_tracing()] widget.
#' @param env Environment in which to evaluate `expr`.
#' @param quoted Whether `expr` is quoted.
#' @return A Shiny render function.
#' @family widgets
#' @keywords internal
#' @export
render_gram_tracing <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) {
    expr <- substitute(expr)
  }
  htmlwidgets::shinyRenderWidget(
    expr,
    gram_tracingOutput,
    env,
    quoted = TRUE
  )
}
