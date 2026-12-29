# Which mapping points count. MESH holds the rules; this holds what the sliders
# start from and what the map shows for a given setting of them.

# The setting a map opens with: the one it was made with. A map that does not
# say how it was made opens with every point in reach.
gm_choice_start <- function(shell) {
  limits <- MESH::mesh_point_limits(shell)
  distance <- shell$points$signed_distance
  far <- function(values, limit) {
    values <- values[is.finite(values)]
    most <- max(1, ceiling(max(0, values)), limit[is.finite(limit)])
    list(at = if (is.finite(limit)) limit else most, most = most)
  }
  inside <- far(-distance, limits[["inside"]])
  outside <- far(distance, limits[["outside"]])
  chosen <- any(!is.na(shell$points$vendor_used))
  list(
    inside = inside$at, outside = outside$at,
    # nothing means the vendor's own choice of duplicates
    spacing = if (chosen) NULL else 0,
    most = c(inside = inside$most, outside = outside$most),
    vendor_chose = chosen,
    vendor_colors = FALSE,
    reach = limits[["interpolation"]]
  )
}

# What can colour the shell: every value the points have, and what the vendor
# drew on the shell without giving the points a value for it.
gm_map_fields <- function(shell) {
  own <- intersect(names(gm_map_labels), names(shell$points))
  own <- own[vapply(own, function(name) any(is.finite(shell$points[[name]])), NA)]
  drawn <- names(shell$fields)
  # the usual ones first, whatever order the export had them in
  c(own, setdiff(drawn, own))
}

# The values that colour the shell, and whose they are. The point values are
# the source; the vendor's own colours are used when asked for, or when the
# points have no value to work them out from.
gm_map_values <- function(shell, field, accepted = NULL, vendor = FALSE,
                          reach = NULL) {
  drawn <- field %in% names(shell$fields)
  measured <- field %in% names(shell$points) &&
    any(is.finite(shell$points[[field]]))
  if (drawn && (vendor || !measured)) {
    return(list(values = shell$fields[[field]], vendor = TRUE))
  }
  accepted <- accepted %||% rep(TRUE, nrow(shell$points))
  values <- MESH::mesh_color_shell(shell, accepted, fields = field,
                                   distance = reach)[[field]]
  list(values = values, vendor = FALSE)
}

# Accepted points, and the colours they give the shell
gm_choice_apply <- function(shell, choice, field) {
  accepted <- MESH::mesh_accept_points(
    shell, inside = choice$inside, outside = choice$outside,
    spacing = choice$spacing
  )
  colors <- if (length(field) == 1L && !is.na(field)) {
    gm_map_values(shell, field, accepted, isTRUE(choice$vendor_colors), choice$reach)
  }
  list(accepted = accepted, values = colors$values, vendor = colors$vendor)
}

gm_choice_note <- function(shell, choice, field) {
  count <- function(n) format(n, big.mark = ",")
  colors <- if (is.null(choice$values)) {
    NULL
  } else if (!choice$vendor) {
    "Colors are calculated from these points."
  } else if (any(is.finite(shell$points[[field]]))) {
    "Colors are the vendor's."
  } else {
    "The points have no value for this color, so it is the vendor's."
  }
  paste(c(
    paste0(count(sum(choice$accepted)), " of ", count(length(choice$accepted)),
           " points used."),
    gm_decided_note(shell$points$decision),
    colors
  ), collapse = " ")
}

gm_decided_note <- function(decision) {
  said <- c(accept = "accepted", reject = "rejected")
  count <- vapply(names(said), function(name) sum(decision %in% name), 0L)
  said <- paste(count, said)[count > 0]
  if (length(said)) paste0("By hand: ", paste(said, collapse = ", "), ".")
}
