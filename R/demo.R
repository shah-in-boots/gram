#' Download public data to try gram on
#'
#' Fetches two open PhysioNet datasets, about 30 MB, into a folder that
#' [gram_app()] can open:
#'
#' - **ARGO**: a CARTO 3 left ventricular map from one patient with ventricular
#'   tachycardia, with 157 annotated electrograms. Orrù et al. 2026,
#'   \doi{10.1371/journal.pone.0350993}, CC BY-NC-SA 4.0.
#' - **Intracardiac Atrial Fibrillation Database**: surface leads and a
#'   decapolar catheter in atrial fibrillation and flutter, two records.
#'
#' No open dataset pairs an EP recording with a map from the same procedure.
#' To try the comparison, a third record is made from the ARGO map itself:
#' its recordings end to end, resampled to 977 Hz, at 80 percent size, with
#' noise and breathing added. It is named `simulated-ep-study` because that is
#' what it is: it exercises the alignment but says nothing about how well two
#' real systems agree.
#'
#' @param dir Folder to download into.
#' @return `dir`, invisibly.
#' @family library
#' @export
demo_studies <- function(dir = file.path(tools::R_user_dir("gram", "data"), "demo")) {
  if (!requireNamespace("MESH", quietly = TRUE)) {
    stop("demo_studies() needs the MESH package", call. = FALSE)
  }
  dir <- path.expand(dir)
  site <- "https://physionet-open.s3.amazonaws.com/"
  argo <- file.path(dir, "argo-pt1")
  fetch <- function(urls, files) {
    todo <- !file.exists(files) | file.size(files) == 0
    if (!any(todo)) return(invisible())
    for (folder in unique(dirname(files))) {
      dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    }
    # libcurl takes a vector and fetches it side by side
    status <- utils::download.file(
      urls[todo], files[todo], method = "libcurl", mode = "wb", quiet = TRUE
    )
    if (any(status != 0) || any(!file.exists(files))) {
      stop("the download did not finish; run demo_studies() again to resume",
           call. = FALSE)
    }
  }

  base <- paste0(site, "argo/1.0.0/ARGODataset_Folder/Pt1/")
  tables <- c("XYZmesh.txt", "ConnectivityList.txt", "MESHcoloring.txt",
              "POS_POINTS.txt", "AblationPoints.txt")
  message("Downloading the ARGO map (about 25 MB)")
  fetch(paste0(base, tables), file.path(argo, tables))
  points <- utils::read.csv(file.path(argo, "POS_POINTS.txt"))$Point
  files <- as.vector(outer(
    paste0("P", points), c(".hea", ".dat", ".annotation_consensus"), paste0
  ))
  fetch(paste0(base, files), file.path(argo, files))

  message("Downloading two atrial fibrillation recordings")
  records <- as.vector(outer(
    c("iaf1_ivc", "iaf7_svc"), c(".hea", ".dat", ".qrs"), paste0
  ))
  fetch(paste0(site, "iafdb/1.0.0/", records), file.path(dir, "iafdb", records))

  simulated <- file.path(dir, "simulated-ep-study")
  if (!file.exists(file.path(simulated, "simulated-ep-study.hea"))) {
    message("Making a simulated EP study from the map")
    work <- tempfile("gram-demo-")
    on.exit(unlink(work, recursive = TRUE))
    gm_simulate_study(open_map(argo, cache_dir = work), simulated)
  }
  message("Ready. Open it with gram_app(\"", dir, "\")")
  invisible(dir)
}

gm_simulate_study <- function(map, dir) {
  points <- lapply(map$recordings$points$point_id, point_signal, map = map)
  signal <- points[[1L]]
  m <- do.call(rbind, lapply(points, function(point) {
    gm_read_matrix(point, list(begin = 0, end = point@n_samples),
                   seq_along(point@channels))
  }))
  m <- 0.8 * gm_resample(m, signal@sample_rate, 977)
  # the same noise every time, without disturbing the caller's random numbers
  noise <- gm_with_seed(1, matrix(stats::rnorm(length(m), 0, 0.01), nrow(m)))
  breathing <- 0.15 * sin(2 * pi * 0.25 * (seq_len(nrow(m)) - 1) / 977)
  surface <- toupper(signal@channels) %in% gm_search_leads
  m <- m + noise
  m[, surface] <- m[, surface] + breathing
  labels <- sub("^MAP BI$", "ABL D", signal@channels)
  labels <- sub("^MAP UNI([12])$", "ABL UNI \\1", labels)
  order <- c(which(surface), which(!surface))
  gm_write_record(m[, order], labels[order], 977, dir, "simulated-ep-study")
}

gm_with_seed <- function(seed, code) {
  global <- globalenv()
  old <- global$.Random.seed
  on.exit(if (is.null(old)) {
    rm(".Random.seed", envir = global)
  } else {
    assign(".Random.seed", old, envir = global)
  })
  set.seed(seed)
  force(code)
}
