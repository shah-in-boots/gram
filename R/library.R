# Finding and opening what is on disk. A data folder holds recordings from
# several systems in several layouts; this file says what is there and turns
# any one of them into the two handles the rest of gram works on -- a
# StudyCache for a recording, a mapped surface for a map.
#
# The data folder is only ever read. Everything derived from it -- a converted
# recording, an overview, an imported map -- goes to gram's own cache folder.

#' List the studies in a data folder
#'
#' Walks `dir` and reports the recordings and maps gram can open. It goes by
#' file names and the first lines of candidate files, so it is quick on large
#' studies. A mapping export still in its `.zip` is listed too, unless it has
#' been unpacked beside it. A folder recognised as one mapping export is one row, and is not
#' searched further.
#'
#' @param dir Folder to search.
#' @param depth How many levels of folders to go down.
#' @param max_folders Stop after this many folders, with a warning.
#' @return A data frame with one row per item: `kind` (`"signal"` or `"map"`),
#'   `format`, `name`, `path`, and `size` in bytes (`NA` for a folder).
#' @seealso [open_study()], [open_map()]
#' @family library
#' @export
find_studies <- function(dir, depth = 6, max_folders = 2000) {
  dir <- normalizePath(path.expand(dir), winslash = "/", mustWork = FALSE)
  if (!dir.exists(dir)) {
    stop("there is no folder at ", dir, call. = FALSE)
  }
  has_mesh <- requireNamespace("MESH", quietly = TRUE)
  found <- list()
  add <- function(kind, format, path) {
    found[[length(found) + 1L]] <<- data.frame(
      kind = kind,
      format = format,
      # relative to the folder searched, since names repeat between patients
      name = substring(path, nchar(dir) + 2L),
      path = path,
      size = if (dir.exists(path)) NA_real_ else file.size(path)
    )
  }

  queue <- list(list(path = dir, depth = 0))
  visited <- 0L
  while (length(queue) > 0L) {
    here <- queue[[1L]]
    queue <- queue[-1L]
    visited <- visited + 1L
    if (visited > max_folders) {
      warning(
        "stopped after ", max_folders, " folders; point at a smaller folder ",
        "or raise `max_folders`",
        call. = FALSE
      )
      break
    }
    if (grepl("\\.c?mesh$", here$path) &&
          file.exists(file.path(here$path, "manifest.json"))) {
      add("map", "mesh bundle", here$path)
      next
    }
    if (has_mesh) {
      format <- tryCatch(MESH::mesh_detect_format(here$path), error = function(e) NA)
      if (!is.na(format)) {
        add("map", c(carto = "CARTO 3", ensite = "EnSite", argo = "ARGO")[[format]], here$path)
        next
      }
    }
    entries <- list.files(here$path, full.names = TRUE)
    folders <- dir.exists(entries)
    for (file in entries[!folders]) {
      format <- gm_detect_signal(file)
      if (!is.na(format)) {
        add("signal", format, file)
      } else if (has_mesh && grepl("\\.zip$", file, ignore.case = TRUE) &&
                   !dir.exists(tools::file_path_sans_ext(file))) {
        # an archive already unpacked beside itself would be listed twice
        format <- gm_detect_zipped_map(file)
        if (!is.na(format)) {
          add("map", format, file)
        }
      }
    }
    if (here$depth < depth) {
      queue <- c(queue, lapply(entries[folders], function(path) {
        list(path = path, depth = here$depth + 1)
      }))
    }
  }

  if (length(found) == 0L) {
    return(data.frame(
      kind = character(), format = character(), name = character(),
      path = character(), size = double()
    ))
  }
  out <- do.call(rbind, found)
  # a folder of 12-lead ECGs runs to thousands and would bury the studies
  out <- out[order(out$kind, out$format == "MUSE", tolower(out$name)), ]
  rownames(out) <- NULL
  out
}

# Which mapping system a zipped export came from, or NA, from the names inside
gm_detect_zipped_map <- function(file) {
  inside <- tryCatch(
    suppressWarnings(basename(utils::unzip(file, list = TRUE)$Name)),
    error = function(e) character()
  )
  has <- function(pattern) any(grepl(pattern, inside))
  if (has("(_car\\.txt|_Points?_Export\\.xml)$") && has("\\.mesh$")) {
    "CARTO 3"
  } else if (has("(Landmark|Model).*\\.xml$") && has("^(DxL|Map_).*\\.csv$")) {
    "EnSite"
  } else {
    NA_character_
  }
}

# Which recording system a file came from, or NA. The extension narrows it and
# the first lines settle it.
gm_detect_signal <- function(file) {
  top <- function(n = 3L) {
    tryCatch(
      suppressWarnings(readLines(file, n = n, warn = FALSE, encoding = "bytes")),
      error = function(e) character()
    )
  }
  has <- function(text, lines) any(grepl(text, lines, fixed = TRUE, useBytes = TRUE))
  stem <- tools::file_path_sans_ext(file)
  switch(
    tolower(tools::file_ext(file)),
    hea = if (file.exists(paste0(stem, ".dat"))) "WFDB" else NA_character_,
    txt = if (has("[Header]", top())) {
      "LabSystem Pro"
    } else if (file.exists(paste0(stem, ".inf"))) {
      "CardioLab"
    } else {
      NA_character_
    },
    xml = if (has("RestingECG", top(5L))) "MUSE" else NA_character_,
    NA_character_
  )
}

#' Open a recording from any supported system
#'
#' A WFDB record is opened where it is. A LabSystem Pro (Bard), CardioLab
#' (Prucka), or MUSE export is read with the help of \pkg{EGM} and converted
#' once to WFDB in the cache folder; a whole case is converted a piece at a
#' time, so its size does not matter. Either way the overview that makes a long study quick
#' to scroll is built the first time, in the cache folder.
#'
#' @param path A `.hea` header, a LabSystem Pro or CardioLab `.txt` export, or
#'   a MUSE `.xml` file.
#' @param cache_dir Folder for converted recordings and overviews. The data
#'   folder itself is never written to.
#' @param progress Optional function called with a message at each slow step.
#' @return A `StudyCache`; see [study_cache()].
#' @seealso [find_studies()]
#' @family library
#' @export
open_study <- function(path,
                       cache_dir = tools::R_user_dir("gram", "cache"),
                       progress = NULL) {
  say <- progress %||% function(...) invisible()
  path <- normalizePath(path.expand(path), winslash = "/", mustWork = TRUE)
  format <- gm_detect_signal(path)
  if (is.na(format)) {
    stop("gram does not recognise ", basename(path), " as a recording", call. = FALSE)
  }
  home <- gm_cache_folder(path, cache_dir)

  if (format == "WFDB") {
    cache <- study_cache(path, cache_dir = home)
  } else {
    stem <- gsub("[^A-Za-z0-9_-]+", "-", tools::file_path_sans_ext(basename(path)))
    converted <- file.path(home, paste0(stem, ".hea"))
    if (!file.exists(converted) || file.mtime(converted) < file.mtime(path)) {
      say(paste("Converting", basename(path)))
      if (format == "MUSE") {
        signal <- EGM::read_muse(path)
        EGM::write_wfdb(
          signal, record = stem, record_dir = home,
          units = EGM::signal_units(signal$signal)
        )
      } else {
        gm_convert_text(path, format, stem, home, say)
      }
    }
    cache <- study_cache(converted)
  }

  # a record short enough to draw raw never needs an overview
  if (cache@n_samples > gm_points_per_pixel * 400 && is.null(gm_read_manifest(cache))) {
    say("Building the overview (first time only)")
    build_overview(cache, rebuild = TRUE)
  }
  cache
}

# A LabSystem Pro or CardioLab text export as a 16-bit WFDB record. A whole
# case runs to gigabytes of text, so it is copied a piece at a time and memory
# holds one piece. EGM reads the headers.
#
# LabSystem Pro writes converter counts, which are copied unchanged. CardioLab
# writes values to three decimals, so 1000 counts per unit is exact. That
# reaches +/- 32.767, enough for any electrogram; a channel that goes beyond is
# a pressure in mmHg and is stored at 50 counts per unit instead.
gm_convert_text <- function(path, format, stem, dir, say, chunk = 200000L) {
  bard <- format == "LabSystem Pro"
  header <- if (bard) {
    EGM::read_bard_header(path)
  } else {
    EGM::read_prucka_header(paste0(tools::file_path_sans_ext(path), ".inf"))
  }
  record <- attributes(header)$record_line
  labels <- as.character(header$label)
  count <- length(labels)
  pressure <- rep(FALSE, count)

  data <- file.path(dir, paste0(stem, ".dat"))
  building <- paste0(data, ".part")
  on.exit(unlink(building), add = TRUE)
  repeat {
    written <- gm_copy_text(path, building, count, pressure, bard, say, chunk)
    # a pressure channel shows itself on the way; start over knowing it
    if (is.numeric(written)) break
    pressure <- written
  }
  if (written == 0) {
    stop(basename(path), " holds no samples", call. = FALSE)
  }

  gain <- if (bard) {
    # counts are 16 bits over the channel's range in mV
    sprintf("%.10g/mV", 32768 / as.double(header$additional_gain))
  } else {
    ifelse(pressure, "50/mmHg", "1000/mV")
  }
  gain <- sub("/", "(0)/", gain, fixed = TRUE)
  file.rename(building, data)
  # The start time is left out: gram does not use it, and LabSystem Pro gives
  # a time with no date
  writeLines(
    c(
      sprintf("%s %d %.10g %.0f", stem, count, record$frequency, written),
      sprintf("%s.dat 16 %s 16 0 0 0 0 %s", stem, gain, labels)
    ),
    file.path(dir, paste0(stem, ".hea"))
  )
}

# Copies the samples and returns how many there were per channel, or, as soon
# as a channel does not fit, which channels hold pressures.
gm_copy_text <- function(path, to, count, pressure, bard, say, chunk) {
  from <- file(path, "r")
  on.exit(close(from), add = TRUE)
  out <- file(to, "wb")
  on.exit(close(out), add = TRUE)
  if (bard) {
    repeat {
      line <- readLines(from, n = 1L, warn = FALSE)
      if (!length(line)) return(0)
      if (startsWith(line, "[Data]")) break
    }
  }
  scale <- if (bard) rep(1, count) else ifelse(pressure, 50, 1000)
  size <- file.size(path)
  total <- 0
  repeat {
    values <- scan(
      from, what = double(), n = count * chunk, sep = if (bard) "," else "",
      quiet = TRUE
    )
    # an export cut short can end inside a row
    rows <- length(values) %/% count
    if (rows == 0L) break
    values <- matrix(values[seq_len(rows * count)], nrow = count)
    if (!bard) {
      over <- !pressure & apply(abs(values), 1L, max, na.rm = TRUE) > 32.767
      if (any(over)) return(pressure | over)
    }
    counts <- round(values * scale)
    counts[is.na(counts)] <- 0
    counts <- pmin(pmax(counts, -32768), 32767)
    writeBin(as.integer(counts), out, size = 2L, endian = "little")
    total <- total + rows
    say(sprintf("Converting %s, %.0f%%", basename(path),
                100 * min(1, seek(from) / size)))
  }
  total
}

#' Open an electroanatomical map
#'
#' A `.cmesh` bundle is opened where it is. A vendor export is imported once
#' with [MESH::mesh_import()] into the cache folder and opened from there the
#' next time.
#'
#' @param path A bundle, or the folder or `.zip` of a vendor export.
#' @param map_id Which map to open, when the study holds several. Defaults to
#'   the first.
#' @inheritParams open_study
#' @return A list with `mesh` (the bundle handle), `map_id`, `shell` (see
#'   [MESH::mesh_shell()]), and `recordings` (see [MESH::mesh_recordings()], or
#'   `NULL`). [point_signal()] opens what one point was recorded on.
#' @family library
#' @export
open_map <- function(path,
                     map_id = NULL,
                     cache_dir = tools::R_user_dir("gram", "cache"),
                     progress = NULL) {
  if (!requireNamespace("MESH", quietly = TRUE)) {
    stop(
      "opening a map needs the MESH package: ",
      "remotes::install_github(\"shah-in-boots/MESH\")",
      call. = FALSE
    )
  }
  path <- normalizePath(path.expand(path), winslash = "/", mustWork = TRUE)
  bundle <- path
  if (!file.exists(file.path(path, "manifest.json"))) {
    stem <- gsub("[^A-Za-z0-9_-]+", "-", tools::file_path_sans_ext(basename(path)))
    bundle <- file.path(gm_cache_folder(path, cache_dir), paste0(stem, ".cmesh"))
    if (!gm_bundle_is_current(bundle)) {
      MESH::mesh_import(path, bundle, overwrite = TRUE, progress = progress)
    }
  }
  mesh <- MESH::CommonMesh(bundle, validation = "structure")
  ids <- mesh@map_index$map_id
  map_id <- map_id %||% ids[[1L]]
  if (!map_id %in% ids) {
    stop("the study has no map `", map_id, "`", call. = FALSE)
  }
  list(
    mesh = mesh,
    map_id = map_id,
    shell = MESH::mesh_shell(mesh, map_id),
    recordings = MESH::mesh_recordings(mesh, map_id)
  )
}

# An import made before the shell kept what was cut from it is made again.
# MESH carries over what a person decided in the old one.
gm_bundle_is_current <- function(bundle) {
  manifest <- file.path(bundle, "manifest.json")
  if (!file.exists(manifest)) {
    return(FALSE)
  }
  version <- jsonlite::read_json(manifest)$format_version
  utils::compareVersion(as.character(version %||% "0"), "0.3.2") >= 0
}

#' Open what one mapping point was recorded on
#'
#' Several points can come from one recording, each with its own electrodes.
#' This gives the recording as one point sees it: its own mapping channels
#' first, named by the part they played (`MAP BI`, `MAP UNI1`, `MAP UNI2`,
#' `REF`), then the surface leads and the other reference channels. The mapping
#' channels of other points are left out.
#'
#' @param map A map from [open_map()].
#' @param point_id A `point_id` of `map$shell$points`.
#' @return A `StudyCache` of the point's recording, or `NULL` when it has none.
#'   It lives in the session's temporary folder.
#' @family library
#' @export
point_signal <- function(map, point_id) {
  row <- match(point_id, map$recordings$points$point_id)
  if (length(row) != 1L || is.na(row)) {
    return(NULL)
  }
  point <- map$recordings$points[row, ]
  dir <- gm_cache_folder(paste(point$path, map$map_id, point_id), tempdir())
  if (file.exists(file.path(dir, "point.hea"))) {
    return(study_cache(file.path(dir, "point.hea")))
  }
  record <- study_cache(point$path)
  traces <- map$recordings$traces
  traces <- traces[traces$point_id == point_id, ]
  channels <- map$recordings$channels
  channels <- channels[channels$recording_id == point$recording_id, ]
  rest <- c(
    channels$channel[channels$signal_kind == "surface_ecg"],
    channels$channel[channels$signal_kind == "reference_egm"]
  )
  rest <- setdiff(rest, traces$channel)
  at <- match(c(traces$channel, rest), channels$channel)
  samples <- gm_read_matrix(record, list(begin = 0, end = record@n_samples), at)
  gm_write_record(samples, c(traces$role, rest), record@sample_rate, dir, "point")
}

# One folder per source file. Record names repeat between patients, so the
# folder is keyed by the whole path.
gm_cache_folder <- function(path, cache_dir) {
  key <- tempfile()
  on.exit(unlink(key))
  writeLines(enc2utf8(path), key, useBytes = TRUE)
  folder <- file.path(
    path.expand(cache_dir), "studies",
    substr(unname(tools::md5sum(key)), 1L, 16L)
  )
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  folder
}
