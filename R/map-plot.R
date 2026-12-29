# The mapped surface in 3D. A widget of gram's own draws it, on three.js, which
# comes with the package. The browser does the turning, the cutting away and the
# colouring; R sends the shell once and after that only what changed.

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

# Mapping points sit on the wall, where half of each marker sinks into it. They
# are drawn a little outside instead, away from the middle of the chamber.
gm_lift <- function(positions, vertices, share = 0.02) {
  middle <- colMeans(vertices)
  out <- sweep(as.matrix(positions), 2, middle)
  reach <- share * max(apply(vertices, 2, function(v) diff(range(v))))
  sweep(out * (1 + reach / pmax(sqrt(rowSums(out^2)), reach)), 2, middle, `+`)
}

gm_map_title <- function(field) {
  if (field %in% names(gm_map_labels)) gm_map_labels[[field]] else field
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
      described, "\n", gm_map_labels[[name]], ": ",
      ifelse(is.na(points[[name]]), "none", signif(points[[name]], 3))
    )
  }
  if ("label" %in% names(points)) {
    described <- paste0(described, ifelse(is.na(points$label), "", paste0("\n", points$label)))
  }
  points$described <- described
  points
}

# What the browser needs, in the shapes it needs. Vectors are marked with I(),
# or one of length one would arrive as a bare number.
gm_map_colored <- function(field, values, limits = NULL) {
  known <- length(field) == 1L && !is.na(field)
  if (!known) field <- NULL
  list(
    # four digits are more than a colour can show, and half the message
    values = I(signif(as.numeric(values), 4)),
    limits = I(limits %||% gm_map_limits(field, values)),
    title = if (known) gm_map_title(field) else ""
  )
}
gm_map_labelled <- function(labels) {
  lapply(unname(labels), function(label) {
    rows <- label$vertices[!is.na(label$vertices)]
    # javascript counts from zero
    list(id = label$label_id, name = label$name, kind = label$kind,
         vertices = I(rows - 1L))
  })
}
gm_flat <- function(positions) {
  I(round(as.vector(t(unname(as.matrix(positions)))), 3))
}

# The patient's left, head and front in the map's axes, one after the other
gm_map_axes <- function(orientation) {
  I(as.vector(t(unname(orientation$directions %||% diag(3)))))
}

#' Draw an electroanatomical map
#'
#' Drag to turn the map, scroll to zoom, and drag with the right button to move
#' it. The buttons look at it from the usual directions. "Cut away" takes off
#' the side facing the reader, to look inside, and "See through" makes the shell
#' transparent. "Save picture" writes what is shown to a PNG file. The browser's
#' graphics hardware does all of this; nothing is computed in R meanwhile.
#'
#' Mapping points and ablation points are drawn slightly outside the surface so
#' that they stay visible.
#'
#' The directions follow the map's orientation, which an EnSite export states
#' and [MESH::mesh_orient()] sets. Without one they take the patient's left as
#' x, the head as y and the front as z, which is a guess.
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
#' @param labels Named parts of the heart, as [MESH::mesh_labels()] gives them.
#'   Defaults to those the map was opened with.
#' @param width,height Size of the widget, any CSS size.
#' @return An htmlwidget. In Shiny, a click on a mapping point sets the input
#'   `<id>_point` to its `point_id`.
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
                     labels = map$shell$labels,
                     width = NULL,
                     height = NULL) {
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
  colored <- gm_map_colored(field, values, limits)
  limits <- unclass(colored$limits)
  if (!is.numeric(limits) || length(limits) != 2L || any(!is.finite(limits)) ||
        limits[[1L]] >= limits[[2L]]) {
    stop("`limits` must be two increasing numbers", call. = FALSE)
  }

  axes <- c("x", "y", "z")
  points <- gm_map_dots(shell)
  burned <- if (NROW(shell$lesions)) {
    gm_lift(shell$lesions[axes], shell$vertices)
  } else {
    matrix(numeric(), 0L, 3L)
  }
  rgb <- function(color) as.vector(grDevices::col2rgb(color))
  htmlwidgets::createWidget(
    "gram_map",
    c(
      list(
        map_id = map$map_id,
        vertices = gm_flat(shell$vertices),
        faces = I(as.integer(t(shell$faces)) - 1L),
        ramp = lapply(gm_map_colors, rgb),
        blank = rgb(gm_map_blank),
        axes = gm_map_axes(shell$orientation),
        points = list(
          id = I(as.character(points$point_id)),
          text = I(as.character(points$described)),
          at = gm_flat(points[axes]),
          accepted = I(accepted %||% rep(TRUE, nrow(points)))
        ),
        rejected = isTRUE(rejected),
        lesions = gm_flat(burned),
        show_lesions = isTRUE(lesions),
        labels = gm_map_labelled(labels),
        selected = selected
      ),
      colored
    ),
    width = width, height = height, package = "gram",
    sizingPolicy = htmlwidgets::sizingPolicy(
      defaultWidth = "100%", defaultHeight = 560, padding = 0,
      browser.fill = TRUE
    )
  )
}

gm_map_output <- function(id, height = "560px") {
  htmlwidgets::shinyWidgetOutput(id, "gram_map", "100%", height, package = "gram")
}
gm_render_map <- function(expr, env = parent.frame()) {
  htmlwidgets::shinyRenderWidget(
    substitute(expr), gm_map_output, env, quoted = TRUE
  )
}

# What has to be sent to take the drawn map from one state to another
gm_map_patch <- function(from, to) {
  changed <- function(...) !identical(from[c(...)], to[c(...)])
  patch <- list()
  if (changed("point")) patch["selected"] <- list(to$point)
  if (changed("lesions")) patch$show_lesions <- to$lesions
  if (changed("accepted")) patch$accepted <- I(to$accepted)
  if (changed("rejected")) patch$rejected <- to$rejected
  if (changed("orientation")) patch$axes <- gm_map_axes(to$orientation)
  if (changed("labels")) patch$labels <- gm_map_labelled(to$labels)
  if (changed("field", "limits", "values") && !is.null(to$values)) {
    colored <- gm_map_colored(to$field, to$values, to$limits)
    if (!changed("values")) colored$values <- NULL
    patch <- c(patch, colored)
  }
  patch
}
