# The mapped surface in 3D. Plotly draws it: it is already an optional gram
# dependency, needs no network, and its click events carry a point's identity.

# Red to purple, in the order both CARTO and EnSite use: red is low voltage or
# early activation, purple is high voltage or late activation
gm_map_colors <- c("#d7191c", "#fd8d3c", "#fee34a", "#4dac26", "#2c9fd1", "#3f4fb5", "#7b3294")
gm_map_blank <- "#b9b4ab"

gm_map_labels <- c(
  bipolar_voltage = "Bipolar voltage (mV)",
  unipolar_voltage = "Unipolar voltage (mV)",
  lat = "Local activation time (ms)",
  impedance = "Impedance (ohm)",
  force = "Contact force (g)",
  peak_negative = "Negative peak (mV)",
  peak_frequency = "Peak frequency (Hz)",
  cfe_mean = "CFE mean (ms)",
  cfe_stddev = "CFE standard deviation (ms)",
  fractionation = "Fractionation (count)",
  score = "Vendor's beat score"
)

# Colour limits a reader expects: 0.5 to 1.5 mV for bipolar scar and border
# zone, otherwise the middle 96 percent of what is there
gm_map_limits <- function(field, values) {
  if (identical(field, "bipolar_voltage")) {
    return(c(0.5, 1.5))
  }
  values <- values[is.finite(values)]
  if (length(values) == 0L) {
    return(c(0, 1))
  }
  limits <- unname(stats::quantile(values, c(0.02, 0.98)))
  if (limits[[1L]] == limits[[2L]]) limits + c(-0.5, 0.5) else signif(limits, 3)
}

gm_map_ramp <- function(values, limits) {
  share <- (values - limits[[1L]]) / (limits[[2L]] - limits[[1L]])
  share <- pmin(pmax(share, 0), 1)
  colors <- rep(gm_map_blank, length(values))
  known <- is.finite(share)
  rgb <- grDevices::colorRamp(gm_map_colors)(share[known])
  colors[known] <- grDevices::rgb(rgb, maxColorValue = 255)
  colors
}

# Mapping points sit on the wall, where half of each marker sinks into it. They
# are drawn a little outside instead, away from the middle of the chamber.
gm_lift <- function(positions, vertices, share = 0.02) {
  middle <- colMeans(vertices)
  out <- sweep(as.matrix(positions), 2, middle)
  reach <- share * max(apply(vertices, 2, function(v) diff(range(v))))
  sweep(out * (1 + reach / pmax(sqrt(rowSums(out^2)), reach)), 2, middle, `+`)
}

# Where the mark of a selected point goes, on the lifted position
gm_map_mark <- function(map, selected) {
  points <- map$shell$points
  at <- if (is.null(selected)) integer() else which(points$point_id == selected)
  if (length(at) != 1L) {
    return(NULL)
  }
  as.list(gm_lift(points[at, c("x", "y", "z")], map$shell$vertices)[1L, ])
}

gm_map_title <- function(field) {
  if (field %in% names(gm_map_labels)) gm_map_labels[[field]] else field
}

# The drawn map as the app sends it. A plotly widget carries its data twice,
# once as given and once as built, and reports every hover and every turn of the
# map back to R. The browser needs the data once, and gram listens to clicks.
gm_map_widget <- function(plot) {
  plot <- plotly::plotly_build(plot)
  plot$x[c("attrs", "cur_data", "visdat")] <- NULL
  plot$x$shinyEvents <- I("plotly_click")
  plot
}

# Which trace is which, counted from zero as plotly does. The app changes these
# in place: sending a whole map again for every click is what makes one slow.
gm_map_traces <- function(widget) {
  stats::setNames(
    seq_along(widget$x$data) - 1L,
    vapply(widget$x$data, function(trace) trace$meta[[1L]], "")
  )
}

# Every mapping point as it is drawn: lifted off the wall, with its hover text
gm_map_dots <- function(shell) {
  points <- shell$points
  axes <- c("x", "y", "z")
  if (!nrow(points)) {
    return(points)
  }
  points[axes] <- as.data.frame(gm_lift(points[axes], shell$vertices))
  described <- paste0("Point ", points$vendor_point_id)
  for (name in intersect(names(gm_map_labels), names(points))) {
    described <- paste0(
      described, "<br>", gm_map_labels[[name]], ": ",
      ifelse(is.na(points[[name]]), "none", signif(points[[name]], 3))
    )
  }
  if ("label" %in% names(points)) {
    described <- paste0(described, "<br>", ifelse(is.na(points$label), "", points$label))
  }
  points$described <- described
  points
}

#' Draw an electroanatomical map
#'
#' Mapping points and ablation points are drawn slightly outside the surface so
#' that they stay visible. Drag to turn the map freely, scroll to zoom, and drag
#' with the right button to move it. The browser's graphics hardware does that
#' on its own; nothing is computed in R while the map is being handled.
#'
#' @param map A map from [open_map()].
#' @param field Which value colours the surface, such as `"bipolar_voltage"` or
#'   `"lat"`. Defaults to the first the map has. Parts of the surface with no
#'   value are grey.
#' @param colors `"points"` works the colours out from the accepted mapping
#'   points. `"vendor"` takes those the mapping system exported, where it did.
#'   A value the points do not have is always the vendor's.
#' @param reach How far from a point, in mm, the surface is still coloured from
#'   it. Defaults to the distance the map was made with, or 10 mm.
#' @param limits Two numbers, the ends of the colour scale. Defaults to 0.5 and
#'   1.5 mV for bipolar voltage and to the range of the data otherwise.
#' @param selected `point_id` of a mapping point to mark.
#' @param lesions Whether to draw ablation points.
#' @param accepted One `TRUE` or `FALSE` per mapping point, as
#'   [MESH::mesh_accept_points()] gives. Rejected points are drawn grey, or not
#'   at all. Defaults to all of them accepted.
#' @param rejected Whether to draw rejected points.
#' @param cut Whether to draw, faintly, the parts that were removed from the
#'   shell on the mapping system.
#' @param source Plotly source name, for reading clicks in Shiny. A click on a
#'   mapping point carries its `point_id` as `customdata`.
#' @return A plotly widget.
#' @family map
#' @export
plot_map <- function(map,
                     field = NULL,
                     limits = NULL,
                     selected = NULL,
                     lesions = TRUE,
                     accepted = NULL,
                     rejected = FALSE,
                     colors = c("points", "vendor"),
                     reach = NULL,
                     cut = FALSE,
                     source = "gram-map") {
  if (!requireNamespace("plotly", quietly = TRUE)) {
    stop("plot_map() needs the plotly package", call. = FALSE)
  }
  shell <- map$shell
  colors <- match.arg(colors)
  field <- field %||% gm_map_fields(shell)[1L]
  if (length(field) != 1L || is.na(field) || !field %in% gm_map_fields(shell)) {
    field <- NULL
  }
  values <- if (is.null(field)) {
    rep(NA_real_, nrow(shell$vertices))
  } else {
    gm_map_values(shell, field, accepted, colors == "vendor", reach)$values
  }
  limits <- limits %||% gm_map_limits(field, values)
  if (!is.numeric(limits) || length(limits) != 2L || any(!is.finite(limits)) ||
        limits[[1L]] >= limits[[2L]]) {
    stop("`limits` must be two increasing numbers", call. = FALSE)
  }

  plot <- plotly::plot_ly(source = source)
  plot <- plotly::add_trace(
    plot,
    type = "mesh3d", meta = "surface",
    x = shell$vertices[, 1], y = shell$vertices[, 2], z = shell$vertices[, 3],
    # plotly counts vertices from zero
    i = shell$faces[, 1] - 1, j = shell$faces[, 2] - 1, k = shell$faces[, 3] - 1,
    vertexcolor = gm_map_ramp(values, limits),
    lighting = list(ambient = 0.65, diffuse = 0.6, specular = 0.08, roughness = 0.9),
    flatshading = FALSE,
    hoverinfo = "skip",
    showlegend = FALSE
  )

  if (!is.null(shell$cut)) {
    gone <- shell$cut
    plot <- plotly::add_trace(
      plot,
      type = "mesh3d", meta = "cut", visible = isTRUE(cut),
      x = gone$vertices[, 1], y = gone$vertices[, 2], z = gone$vertices[, 3],
      i = gone$faces[, 1] - 1, j = gone$faces[, 2] - 1, k = gone$faces[, 3] - 1,
      color = I("#c9793f"), opacity = 0.3, hoverinfo = "skip",
      showlegend = FALSE
    )
  }

  axes <- c("x", "y", "z")
  points <- gm_map_dots(shell)
  accepted <- accepted %||% rep(TRUE, nrow(points))
  if (nrow(points) > 0L) {
    draw <- function(plot, which, meta, name, color, visible, share) {
      dots <- points[which, ]
      # plotly drops a trace without points, and the app needs it to be there
      if (!nrow(dots)) {
        dots <- points[1L, ]
        visible <- FALSE
      }
      plotly::add_trace(
        plot,
        type = "scatter3d", mode = "markers", meta = meta, visible = visible,
        x = dots$x, y = dots$y, z = dots$z,
        customdata = dots$point_id, text = dots$described, hoverinfo = "text",
        marker = list(
          # thousands of points at full size would hide the surface
          size = share * if (nrow(points) > 1500) 2 else 4.5,
          color = color, line = list(color = "#2a2520", width = 1)
        ),
        name = name
      )
    }
    plot <- draw(plot, accepted, "points", "Mapping points", "#ffffff", TRUE, 1)
    plot <- draw(plot, !accepted, "rejected", "Rejected points", "#8d867b",
                 isTRUE(rejected), 0.8)
  }
  if (!is.null(shell$lesions) && nrow(shell$lesions) > 0L) {
    burned <- gm_lift(shell$lesions[axes], shell$vertices)
    plot <- plotly::add_trace(
      plot,
      type = "scatter3d", mode = "markers", meta = "lesions",
      visible = isTRUE(lesions),
      x = burned[, 1], y = burned[, 2], z = burned[, 3],
      hoverinfo = "name",
      marker = list(size = 5.5, color = "#7a1f1f", opacity = 0.9),
      name = "Ablation"
    )
  }
  if (nrow(points) > 0L) {
    mark <- gm_map_mark(map, selected)
    plot <- plotly::add_trace(
      plot,
      type = "scatter3d", mode = "markers", meta = "selected",
      visible = !is.null(mark),
      x = mark$x %||% points$x[[1L]], y = mark$y %||% points$y[[1L]],
      z = mark$z %||% points$z[[1L]],
      hoverinfo = "skip",
      marker = list(size = 13, color = "#111111", symbol = "circle-open",
                    line = list(color = "#111111", width = 4)),
      name = "Selected"
    )
  }
  if (!is.null(field)) {
    # vertex colours have no colour bar of their own; an unseen point carries it
    steps <- seq(0, 1, length.out = length(gm_map_colors))
    plot <- plotly::add_trace(
      plot,
      type = "scatter3d", mode = "markers", meta = "scale",
      x = shell$vertices[1, 1], y = shell$vertices[1, 2], z = shell$vertices[1, 3],
      hoverinfo = "skip", showlegend = FALSE,
      marker = list(
        size = 0.01, opacity = 0, color = limits[[1L]],
        cmin = limits[[1L]], cmax = limits[[2L]], showscale = TRUE,
        colorscale = lapply(seq_along(steps), function(i) {
          list(steps[[i]], gm_map_colors[[i]])
        }),
        colorbar = list(
          title = list(text = gm_map_title(field), side = "right"),
          len = 0.7, thickness = 14
        )
      )
    )
  }

  # true proportions, as large as the frame allows
  size <- apply(shell$vertices, 2, function(v) diff(range(v)))
  size <- as.list(1.6 * size / max(size))
  names(size) <- axes
  hidden <- list(visible = FALSE, showspikes = FALSE)
  plot <- plotly::layout(
    plot,
    scene = list(
      xaxis = hidden, yaxis = hidden, zaxis = hidden,
      aspectmode = "manual", aspectratio = size,
      # free rotation; the default keeps one axis upright
      dragmode = "orbit",
      camera = list(projection = list(type = "orthographic"))
    ),
    # keep the reader's view when the colours or the selection change
    uirevision = map$map_id,
    margin = list(l = 0, r = 0, t = 0, b = 0),
    paper_bgcolor = "rgba(0,0,0,0)",
    modebar = list(bgcolor = "rgba(0,0,0,0)", color = "#8d867b",
                   activecolor = "#2a2520"),
    legend = list(orientation = "h", x = 0, y = 0)
  )
  plotly::config(plot, displaylogo = FALSE, scrollZoom = TRUE)
}
