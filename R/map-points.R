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
    vendor_chose = chosen
  )
}

# Accepted points, and the values that colour the shell. At the starting
# setting the colours are the vendor's own; otherwise MESH works them out.
gm_choice_apply <- function(shell, choice, field) {
  start <- gm_choice_start(shell)
  keys <- c("inside", "outside", "spacing")
  untouched <- identical(
    lapply(choice[keys], as.double), lapply(start[keys], as.double)
  )
  accepted <- MESH::mesh_accept_points(
    shell, inside = choice$inside, outside = choice$outside,
    spacing = choice$spacing
  )
  values <- NULL
  if (!untouched && length(field) == 1L && !is.na(field)) {
    values <- MESH::mesh_color_shell(shell, accepted, fields = field)[[field]]
  }
  list(accepted = accepted, values = values, untouched = untouched)
}

gm_choice_note <- function(shell, choice, field) {
  total <- length(choice$accepted)
  count <- function(n) format(n, big.mark = ",")
  colors <- if (is.null(field) || is.na(field)) {
    NULL
  } else if (choice$untouched) {
    "Colors are the vendor's."
  } else if (is.null(choice$values)) {
    "The points have no value for this color, so the vendor's stays."
  } else {
    "Colors are recalculated from these points, not the vendor's."
  }
  paste(c(
    paste0(count(sum(choice$accepted)), " of ", count(total), " points used."),
    colors
  ), collapse = " ")
}
