# The pilot application: one window on a data folder. Each tab is a module
# that takes what the earlier ones opened, so the tabs know nothing of each
# other:
#
#   Library   what is in the folder              -> study(), map()
#   Study     scroll the EP recording            -> its window and channels
#   Map       the surface and one mapping point  -> point()
#   Compare   that point against the study       -> a comparison record
#   Present   the tracing grammar on any of them
#
# "Send to Present" is a plain request -- a StudyCache, a window, channels --
# so whatever can be drawn can be presented.

gm_app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = "#fbf8f3", fg = "#2a2520", primary = "#8b5f5f", secondary = "#6b6660",
    danger = "#b03a2e",
    base_font = "system-ui, -apple-system, 'Segoe UI', sans-serif",
    "border-radius" = "4px"
  )
}

#' Explore a data folder of EP studies and maps
#'
#' Opens an application on everything [find_studies()] finds in `data_dir`:
#' scroll a multichannel recording, turn a map over and look at the electrogram
#' behind any point, line a mapping point up with the EP study, and build a
#' step-by-step tracing for teaching.
#'
#' Nothing in `data_dir` is changed, and nothing leaves the computer.
#'
#' @param data_dir Folder holding the studies.
#' @param cache_dir Folder for converted recordings, overviews, and imported
#'   maps.
#' @param ... Passed to [shiny::shinyApp()].
#' @return A Shiny app object.
#' @seealso [demo_studies()] for public data to try it on.
#' @family controller
#' @export
gram_app <- function(data_dir = "~/data",
                     cache_dir = tools::R_user_dir("gram", "cache"),
                     ...) {
  for (package in c("shiny", "bslib")) {
    if (!requireNamespace(package, quietly = TRUE)) {
      stop("gram_app() needs the ", package, " package", call. = FALSE)
    }
  }

  ui <- bslib::page_navbar(
    title = "gram",
    id = "tab",
    theme = gm_app_theme(),
    fillable = c("Map", "Present"),
    header = shiny::tags$head(shiny::tags$style(gm_app_css)),
    bslib::nav_panel("Library", libraryUI("library", data_dir)),
    bslib::nav_panel("Study", studyUI("study")),
    bslib::nav_panel("Map", mapUI("map")),
    bslib::nav_panel("Compare", compareUI("compare")),
    bslib::nav_panel("Present", presentUI("present"))
  )

  server <- function(input, output, session) {
    go <- function(tab) bslib::nav_select("tab", tab, session = session)
    request <- shiny::reactiveVal(NULL)
    present <- function(cache, window, channels) {
      request(list(cache = cache, window = window, channels = channels,
                   id = stats::runif(1)))
      go("Present")
    }
    opened <- libraryServer("library", cache_dir, go)
    studyView <- studyServer("study", opened$study, present)
    point <- mapServer("map", opened$map, opened$choose_map, present, go)
    compareServer("compare", opened$study, opened$map, point, studyView, present)
    presentServer("present", request)
  }
  shiny::shinyApp(ui, server, ...)
}

gm_app_css <- "
.gram-uplot-panels .gram-row { margin-bottom: 0; }
.gram-bar { display: flex; flex-wrap: wrap; gap: .4rem; align-items: center; }
.gram-bar .form-group { margin-bottom: 0; }
.gram-labels { display: flex; flex-wrap: wrap; gap: .3rem .5rem; }
.gram-label { border: 1px solid #cfc8bc; border-radius: 4px; padding: 0 .1rem 0 .5rem; font-size: .9rem; }
.gram-label small { color: #6b6660; }
.gram-label button { border: 0; background: none; color: #6b6660; }
.gram-note { color: #6b6660; font-size: .9rem; }
.gram-empty { padding: 3rem 1rem; text-align: center; color: #6b6660; }
.gram-verdict { font-size: 1.05rem; }
textarea.form-control { font-family: ui-monospace, Menlo, monospace; font-size: .82rem; }
"

# Run something slow or fallible: show what it is doing, and turn an error into
# a message the reader can act on instead of a dead session
gm_attempt <- function(message, code) {
  shiny::withProgress(message = message, value = NULL, {
    tryCatch(
      code(function(detail) shiny::setProgress(detail = detail)),
      error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 12)
        NULL
      }
    )
  })
}

gm_empty <- function(...) shiny::div(class = "gram-empty", ...)

gm_clock <- function(seconds) {
  sprintf("%d:%02d:%06.3f", as.integer(seconds %/% 3600),
          as.integer(seconds %/% 60 %% 60), seconds %% 60)
}


# library ---------------------------------------------------------------

libraryUI <- function(id, data_dir) {
  ns <- shiny::NS(id)
  bslib::card(
    shiny::div(
      class = "gram-bar",
      shiny::textInput(ns("dir"), NULL, value = data_dir, width = "28rem"),
      shiny::actionButton(ns("scan"), "Search folder", class = "btn-primary")
    ),
    shiny::uiOutput(ns("summary")),
    bslib::layout_columns(
      shiny::div(
        shiny::h5("EP studies"),
        shiny::selectInput(ns("signal"), NULL, character(), size = 14,
                           selectize = FALSE, width = "100%"),
        shiny::actionButton(ns("open_signal"), "Open study")
      ),
      shiny::div(
        shiny::h5("Maps"),
        shiny::selectInput(ns("map"), NULL, character(), size = 14,
                           selectize = FALSE, width = "100%"),
        shiny::actionButton(ns("open_map"), "Open map")
      )
    )
  )
}

libraryServer <- function(id, cache_dir, go) {
  shiny::moduleServer(id, function(input, output, session) {
    found <- shiny::reactiveVal(NULL)
    study <- shiny::reactiveVal(NULL)
    map <- shiny::reactiveVal(NULL)
    map_path <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$scan, {
      result <- gm_attempt("Looking for studies", function(say) find_studies(input$dir))
      if (is.null(result)) {
        result <- data.frame(kind = character(), name = character(),
                             format = character(), path = character())
      }
      found(result)
      choices <- function(kind) {
        rows <- result[result$kind == kind, ]
        # pasting onto no rows still makes one label
        if (nrow(rows) == 0L) return(character())
        stats::setNames(rows$path, paste0(rows$name, "  (", rows$format, ")"))
      }
      shiny::updateSelectInput(session, "signal", choices = choices("signal"))
      shiny::updateSelectInput(session, "map", choices = choices("map"))
    }, ignoreNULL = FALSE)

    output$summary <- shiny::renderUI({
      shiny::req(found())
      signals <- sum(found()$kind == "signal")
      maps <- sum(found()$kind == "map")
      text <- if (signals + maps == 0) {
        paste(
          "Nothing here that gram can read. It looks for WFDB records,",
          "LabSystem Pro, CardioLab and MUSE exports, and CARTO 3, EnSite and",
          "ARGO maps."
        )
      } else {
        paste0(signals, if (signals == 1) " study" else " studies", " and ",
               maps, if (maps == 1) " map." else " maps.")
      }
      shiny::p(class = "gram-note", text)
    })

    shiny::observeEvent(input$open_signal, {
      shiny::req(input$signal)
      opened <- gm_attempt("Opening the study", function(say) {
        open_study(input$signal, cache_dir = cache_dir, progress = say)
      })
      if (!is.null(opened)) {
        study(opened)
        go("Study")
      }
    })

    choose_map <- function(path, map_id = NULL) {
      opened <- gm_attempt("Opening the map", function(say) {
        open_map(path, map_id = map_id, cache_dir = cache_dir, progress = say)
      })
      if (!is.null(opened)) {
        map_path(path)
        map(opened)
      }
      !is.null(opened)
    }
    shiny::observeEvent(input$open_map, {
      shiny::req(input$map)
      if (choose_map(input$map)) go("Map")
    })

    list(
      study = study,
      map = map,
      choose_map = function(map_id) choose_map(shiny::isolate(map_path()), map_id)
    )
  })
}


# study -----------------------------------------------------------------

studyUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::conditionalPanel(
    "output.ready", ns = ns,
    bslib::card(
      shiny::div(
        class = "gram-bar",
        shiny::actionButton(ns("reset"), "Whole study", class = "btn-sm"),
        lapply(gm_sweeps, function(mm) {
          shiny::actionButton(ns(paste0("sweep", mm)), paste(mm, "mm/s"), class = "btn-sm")
        }),
        shiny::actionButton(ns("earlier"), "Earlier", class = "btn-sm"),
        shiny::actionButton(ns("later"), "Later", class = "btn-sm"),
        shiny::textInput(ns("time"), NULL, placeholder = "Go to 1:02:30", width = "9rem"),
        shiny::actionButton(ns("present"), "Send to Present", class = "btn-sm btn-primary")
      ),
      shiny::uiOutput(ns("status")),
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          position = "right", width = 210,
          shiny::uiOutput(ns("channel_picker")),
          shiny::uiOutput(ns("annotator_picker"))
        ),
        gram_plotOutput(ns("viewer"), height = "auto")
      ),
      bslib::accordion(
        open = FALSE,
        bslib::accordion_panel(
          "Signal check",
          shiny::p(class = "gram-note",
                   "Read from the samples on screen. A flat or clipped channel is worth a look before it is compared or shown."),
          shiny::tableOutput(ns("check"))
        )
      )
    )
  ) |>
    shiny::tagList(shiny::conditionalPanel(
      "!output.ready", ns = ns,
      gm_empty("Open an EP study from the Library to see it here.")
    ))
}

studyServer <- function(id, study, present) {
  shiny::moduleServer(id, function(input, output, session) {
    window <- shiny::reactiveVal(NULL)
    output$ready <- shiny::reactive(!is.null(study()))
    shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)

    # Ten seconds, not the whole study: a study is read a page at a time, and
    # its shape over hours is one button away
    shiny::observeEvent(study(), {
      window(list(begin = 0, end = min(study()@n_samples,
                                       round(10 * study()@sample_rate))))
    }, priority = 10)

    output$channel_picker <- shiny::renderUI({
      shiny::req(study())
      labels <- study()@channels
      # everything, up to what fits; surface leads give way first
      shown <- seq_along(labels)
      if (length(shown) > 16L) {
        surface <- toupper(labels) %in% setdiff(gm_search_leads, c("I", "AVF", "V1", "V6"))
        shown <- c(shown[!surface], shown[surface])[seq_len(16L)]
      }
      shiny::checkboxGroupInput(
        session$ns("channels"), "Channels",
        choiceNames = as.list(labels), choiceValues = seq_along(labels),
        selected = sort(shown)
      )
    })
    output$annotator_picker <- shiny::renderUI({
      shiny::req(study())
      names <- cache_annotators(study())
      if (length(names) == 0L) return(NULL)
      shiny::checkboxGroupInput(session$ns("annotators"), "Annotations", names)
    })
    chosen <- shiny::reactive({
      picked <- as.integer(input$channels)
      picked[picked <= length(study()@channels)]
    })

    width <- shiny::reactive(input$viewer_width %||% 1000)
    view <- shiny::reactive({
      shiny::req(study(), window(), length(chosen()) > 0L)
      # the window belongs to the study it was set for
      shiny::req(window()$end <= study()@n_samples)
      gm_read_panels(study(), window(), chosen(), width_px = width())
    })
    markers <- shiny::reactive({
      shiny::req(study(), window())
      gm_read_markers(study(), input$annotators, window())
    })

    drawn <- shiny::reactiveVal(NULL)
    output$viewer <- render_gram_plot({
      shiny::req(study(), length(chosen()) > 0L)
      first <- shiny::isolate(view())
      drawn(study()@data_path)
      gram_plot(
        first$panels, window = first$window, extent = first$extent,
        scale = list(kind = "elapsed"), panel_height = 62,
        markers = shiny::isolate(markers())
      )
    })
    shiny::observe({
      shiny::req(study(), identical(drawn(), study()@data_path))
      gm_set_data(
        gm_proxy("viewer"), panels = view()$panels, window = view()$window,
        scale = list(kind = "elapsed"), panel_height = 62, markers = markers()
      )
    })

    move <- function(begin, span) {
      span <- min(span, study()@n_samples)
      begin <- min(max(round(begin), 0), study()@n_samples - span)
      window(list(begin = begin, end = begin + span))
    }
    shiny::observeEvent(input$viewer_viewport, {
      wanted <- normalize_selection(study(), input$viewer_viewport)
      if (!is.null(wanted)) window(wanted)
    })
    shiny::observeEvent(input$reset, move(0, study()@n_samples))
    page <- function(direction) {
      span <- window()$end - window()$begin
      move(window()$begin + direction * round(0.9 * span), span)
    }
    shiny::observeEvent(input$earlier, page(-1))
    shiny::observeEvent(input$later, page(1))
    lapply(gm_sweeps, function(mm) {
      shiny::observeEvent(input[[paste0("sweep", mm)]], {
        window(gm_zoom_window(study(), window(), mm, width(), 96 / 25.4))
      })
    })
    shiny::observeEvent(input$time, {
      seconds <- gm_parse_clock(input$time)
      shiny::req(seconds)
      span <- window()$end - window()$begin
      move(seconds * study()@sample_rate - span / 2, span)
    })

    output$status <- shiny::renderUI({
      shiny::req(study(), view())
      rate <- study()@sample_rate
      span <- (window()$end - window()$begin) / rate
      shiny::p(
        class = "gram-note",
        paste0(
          study()@stem, " at ", format(rate), " Hz, ",
          gm_clock(study()@n_samples / rate), " long. Showing ",
          gm_clock(window()$begin / rate), " to ", gm_clock(window()$end / rate),
          " (", format(width() / (96 / 25.4) / span, digits = 3), " mm/s). ",
          if (identical(view()$resolution, "raw")) {
            "Every sample is drawn."
          } else {
            "Zoomed out, so peaks are drawn rather than every sample."
          },
          " Drag to zoom, scroll sideways to move."
        )
      )
    })
    output$check <- shiny::renderTable({
      gm_check_signal(view()$panels)
    }, digits = 3)

    shiny::observeEvent(input$present, {
      seconds <- (window()$end - window()$begin) / study()@sample_rate
      if (seconds > 10) {
        shiny::showNotification(
          "Zoom in to 10 seconds or less first, so the electrograms stay readable.",
          type = "warning"
        )
        return()
      }
      present(study(), window(), chosen())
    })

    list(window = window, channels = chosen, move = move)
  })
}

# What a reader would notice by eye on one channel, for all of them at once
gm_check_signal <- function(panels) {
  rows <- lapply(panels, function(panel) {
    y <- panel$y[is.finite(panel$y)]
    span <- diff(range(y))
    top <- max(abs(y))
    # a run stuck at the largest value is an amplifier at its limit
    held <- if (top > 0) rle(abs(y) >= top * 0.999) else NULL
    stuck <- !is.null(held) && any(held$values & held$lengths >= 8L)
    levels <- length(unique(y))
    data.frame(
      Channel = panel$label,
      `Lowest (mV)` = min(y), `Highest (mV)` = max(y),
      Note = if (span == 0) {
        "Flat"
      } else if (levels <= 8L && length(y) > 500L) {
        paste("Only", levels, "distinct values: resolution was lost")
      } else if (stuck) {
        "Held at its limit: may be clipped"
      } else {
        ""
      },
      check.names = FALSE
    )
  })
  do.call(rbind, rows)
}

# Annotations inside the window, as viewer markers. Beyond a few hundred they
# are a grey wall rather than information.
gm_read_markers <- function(cache, annotators, window, most = 300L) {
  if (length(annotators) == 0L) {
    return(NULL)
  }
  annotators <- intersect(annotators, cache_annotators(cache))
  colors <- rep(c("#2f6f9f", "#a85a22", "#6a589a", "#4c6a58"), length.out = length(annotators))
  found <- lapply(seq_along(annotators), function(i) {
    marks <- tryCatch(
      as.data.frame(EGM::read_annotation(
        cache@stem, annotators[[i]], record_dir = cache@dir
      )),
      # a sidecar that is not an annotation file has nothing to mark
      error = function(e) NULL
    )
    marks <- marks[marks$sample >= window$begin & marks$sample < window$end, ]
    if (is.null(marks) || nrow(marks) == 0L) return(NULL)
    data.frame(
      x = marks$sample / cache@sample_rate,
      label = ifelse(is.na(marks$aux) | !nzchar(marks$aux), marks$type, marks$aux),
      color = colors[[i]]
    )
  })
  out <- do.call(rbind, found)
  if (is.null(out) || nrow(out) > most) NULL else out
}

# "90", "1:30" and "1:02:30.5" as seconds; NULL when it is not a time
gm_parse_clock <- function(text) {
  parts <- suppressWarnings(as.double(strsplit(trimws(text), ":", fixed = TRUE)[[1L]]))
  if (length(parts) == 0L || length(parts) > 3L || anyNA(parts) || any(parts < 0)) {
    return(NULL)
  }
  sum(parts * 60^(rev(seq_along(parts)) - 1))
}


# map -------------------------------------------------------------------

mapUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::conditionalPanel(
      "!output.ready", ns = ns,
      gm_empty("Open a map from the Library to see it here.")
    ),
    shiny::conditionalPanel(
      "output.ready", ns = ns, class = "html-fill-item html-fill-container",
      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
        min_height = "640px",
        bslib::card(
          full_screen = TRUE,
          shiny::div(
            class = "gram-bar",
            shiny::uiOutput(ns("maps")),
            shiny::selectInput(ns("field"), NULL, character(), width = "15rem"),
            shiny::numericInput(ns("low"), NULL, 0.5, step = 0.1, width = "6rem"),
            shiny::span("to"),
            shiny::numericInput(ns("high"), NULL, 1.5, step = 0.1, width = "6rem"),
            shiny::checkboxInput(ns("lesions"), "Ablation", TRUE, width = "6rem")
          ),
          shiny::div(
            class = "gram-bar",
            shiny::sliderInput(ns("inside"), "Furthest inside (mm)", 0, 10, 10,
                               step = 0.5, width = "12rem"),
            shiny::sliderInput(ns("outside"), "Furthest outside (mm)", 0, 10, 10,
                               step = 0.5, width = "12rem"),
            shiny::conditionalPanel(
              "!output.vendor_chose || !input.vendor_spacing", ns = ns,
              shiny::sliderInput(ns("spacing"), "Duplicates within (mm)", 0, 5, 0,
                                 step = 0.25, width = "12rem")
            ),
            shiny::div(
              shiny::checkboxInput(ns("linked"), "Move inside and outside together", FALSE),
              shiny::conditionalPanel(
                "output.vendor_chose", ns = ns,
                shiny::checkboxInput(ns("vendor_spacing"),
                                     "Keep the vendor's choice of duplicates", TRUE)
              ),
              shiny::checkboxInput(ns("rejected"), "Show rejected points", FALSE)
            ),
            shiny::sliderInput(ns("reach"), "Color reach (mm)", 1, 30, 10,
                               step = 0.5, width = "12rem"),
            shiny::div(
              shiny::checkboxInput(ns("vendor_colors"), "Vendor's colors", FALSE),
              shiny::actionButton(ns("vendor_map"), "Back to the start", class = "btn-sm")
            )
          ),
          shiny::uiOutput(ns("used")),
          gm_map_output(ns("surface")),
          shiny::div(
            class = "gram-bar",
            shiny::radioButtons(
              ns("mark"), NULL, inline = TRUE,
              c(`Turn the map` = "look", `Name a spot` = "spot",
                `Name a ring` = "ring", `Name a region` = "region")
            ),
            shiny::conditionalPanel(
              "input.mark != 'look'", ns = ns, class = "gram-bar",
              shiny::selectizeInput(
                ns("label_name"), NULL, c(list(""), gm_label_names()),
                width = "17rem",
                options = list(create = TRUE, placeholder = "Choose or type a name")
              ),
              shiny::actionButton(ns("label_save"), "Save label",
                                  class = "btn-sm btn-primary"),
              shiny::actionButton(ns("label_clear"), "Start over", class = "btn-sm")
            )
          ),
          shiny::uiOutput(ns("labels")),
          shiny::uiOutput(ns("front"))
        ),
        bslib::card(
          full_screen = TRUE,
          shiny::div(
            class = "gram-bar",
            shiny::selectInput(ns("point"), NULL, character(), width = "14rem"),
            shiny::actionButton(ns("previous"), "Previous", class = "btn-sm"),
            shiny::actionButton(ns("next_point"), "Next", class = "btn-sm"),
            shiny::actionButton(ns("compare"), "Compare with study", class = "btn-sm"),
            shiny::actionButton(ns("present"), "Send to Present", class = "btn-sm btn-primary")
          ),
          shiny::div(
            class = "gram-bar",
            shiny::actionButton(ns("accept"), "Accept point", class = "btn-sm"),
            shiny::actionButton(ns("reject"), "Reject point", class = "btn-sm"),
            shiny::actionButton(ns("undecide"), "Leave it to the sliders", class = "btn-sm")
          ),
          shiny::uiOutput(ns("about")),
          gram_plotOutput(ns("egm"), height = "auto")
        )
      )
    )
  )
}

# Maps are optional, and the app opens without them
gm_label_names <- function() {
  if (requireNamespace("MESH", quietly = TRUE)) MESH::mesh_label_names()
}

# Every label with its size and a way to remove it
gm_label_list <- function(labels, input) {
  shiny::div(
    class = "gram-labels",
    lapply(labels, function(label) {
      size <- switch(
        label$kind,
        ring = paste0(" ", round(label$size), " mm around"),
        region = paste0(" ", format(signif(label$size / 100, 2)), " cm\u00b2"),
        ""
      )
      shiny::span(
        class = "gram-label", label$name, shiny::tags$small(size),
        shiny::tags$button(
          type = "button", title = paste("Remove", label$name),
          `aria-label` = paste("Remove", label$name), "\u00d7",
          onclick = sprintf(
            "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
            input, label$label_id
          )
        )
      )
    })
  )
}

mapServer <- function(id, map, choose_map, present, go) {
  shiny::moduleServer(id, function(input, output, session) {
    output$ready <- shiny::reactive(!is.null(map()))
    shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)
    point <- shiny::reactiveVal(NULL)

    output$maps <- shiny::renderUI({
      shiny::req(map())
      index <- map()$mesh@map_index
      if (nrow(index) < 2L) return(NULL)
      shiny::selectInput(
        session$ns("map"), NULL, stats::setNames(index$map_id, gm_map_names(index)),
        selected = map()$map_id, width = "15rem"
      )
    })
    shiny::observeEvent(input$map, {
      if (!identical(input$map, map()$map_id)) choose_map(input$map)
    })

    shiny::observeEvent(map(), {
      fields <- gm_map_fields(map()$shell)
      labels <- ifelse(fields %in% names(gm_map_labels), gm_map_labels[fields], fields)
      shiny::updateSelectInput(session, "field", choices = stats::setNames(fields, labels))
      points <- map()$shell$points
      with_signal <- points$point_id %in% map()$recordings$points$point_id
      shiny::updateSelectInput(
        session, "point",
        choices = stats::setNames(
          points$point_id,
          paste0(points$vendor_point_id, ifelse(with_signal, "", " (no signal)"))
        )
      )
      point(if (nrow(points)) points$point_id[[1L]] else NULL)
      gm_update_limits(session, map(), fields[1L])
    })
    shiny::observeEvent(input$field, {
      gm_update_limits(session, map(), input$field)
    }, ignoreInit = TRUE)

    # The choice of point has three controls and one owner
    shiny::observeEvent(input$point, if (nzchar(input$point)) point(input$point))
    shiny::observeEvent(point(), {
      if (!identical(input$point, point())) {
        shiny::updateSelectInput(session, "point", selected = point())
      }
    })
    step <- function(by) {
      ids <- map()$shell$points$point_id
      at <- match(point(), ids) + by
      if (!is.na(at) && at >= 1L && at <= length(ids)) point(ids[[at]])
    }
    shiny::observeEvent(input$previous, step(-1L))
    shiny::observeEvent(input$next_point, step(1L))
    shiny::observeEvent(input$surface_point, {
      id <- input$surface_point
      if (id %in% map()$shell$points$point_id) point(id)
    })

    # Which points count. The sliders are moved by a new map too, so the
    # setting is held here and not read from them.
    setting <- shiny::reactiveVal(NULL)
    reset_sliders <- function() {
      start <- gm_choice_start(map()$shell)
      setting(start)
      for (side in c("inside", "outside")) {
        shiny::updateSliderInput(session, side, value = start[[side]],
                                 max = start$most[[side]])
      }
      shiny::updateSliderInput(session, "spacing", value = start$spacing %||% 1)
      shiny::updateCheckboxInput(session, "vendor_spacing", value = TRUE)
      shiny::updateCheckboxInput(session, "linked", value = FALSE)
      shiny::updateSliderInput(session, "reach", value = start$reach,
                               max = max(30, start$reach))
      shiny::updateCheckboxInput(session, "vendor_colors", value = FALSE)
    }
    shiny::observeEvent(map(), reset_sliders(), priority = 2)
    shiny::observeEvent(input$vendor_map, reset_sliders())
    output$vendor_chose <- shiny::reactive(isTRUE(setting()$vendor_chose))
    shiny::outputOptions(output, "vendor_chose", suspendWhenHidden = FALSE)
    follow <- function(moved, other) {
      shiny::observeEvent(input[[moved]], {
        if (isTRUE(input$linked) && !identical(input[[moved]], input[[other]])) {
          shiny::updateSliderInput(session, other, value = input[[moved]])
        }
      }, ignoreInit = TRUE)
    }
    follow("inside", "outside")
    follow("outside", "inside")
    # a slider being dragged reports every step; wait until it rests
    sliders <- shiny::debounce(shiny::reactive({
      list(inside = input$inside, outside = input$outside,
           spacing = input$spacing, vendor_spacing = input$vendor_spacing,
           reach = input$reach, vendor_colors = input$vendor_colors)
    }), 250)
    shiny::observeEvent(sliders(), {
      now <- setting()
      shiny::req(now)
      moved <- sliders()
      # a slider stops at half millimetres, which a vendor's limit need not
      start <- gm_choice_start(map()$shell)
      for (side in c("inside", "outside", "reach")) {
        near <- abs(moved[[side]] - start[[side]]) <= 0.25
        now[[side]] <- if (near) start[[side]] else moved[[side]]
      }
      now$vendor_colors <- moved$vendor_colors
      now["spacing"] <- list(
        if (now$vendor_chose && isTRUE(moved$vendor_spacing)) NULL else moved$spacing
      )
      setting(now)
    }, ignoreInit = TRUE)
    field_shown <- shiny::reactive({
      fields <- gm_map_fields(map()$shell)
      # the menus still hold the last map's choices just after a new one opens
      if (isTRUE(input$field %in% fields)) input$field else fields[1L]
    })
    # What was decided by hand is written to the bundle at once. The open map
    # keeps the shell it was read with, so the decisions are held beside it and
    # the surface is not drawn again for each.
    decided <- shiny::reactiveVal(NULL)
    shiny::observeEvent(map(), {
      points <- map()$shell$points
      decided(points$decision %||% rep(NA_character_, nrow(points)))
    }, priority = 2)
    decide <- function(decision) {
      shiny::req(map(), point())
      saved <- tryCatch({
        MESH::mesh_decide_points(map()$mesh, point(), decision, map_id = map()$map_id)
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Not saved:", conditionMessage(e)),
                                type = "error", duration = 12)
        FALSE
      })
      if (!saved) return()
      now <- decided()
      now[match(point(), map()$shell$points$point_id)] <-
        if (decision == "clear") NA_character_ else decision
      decided(now)
    }
    shiny::observeEvent(input$accept, decide("accept"))
    shiny::observeEvent(input$reject, decide("reject"))
    shiny::observeEvent(input$undecide, decide("clear"))

    # Labels are saved at once too, and held beside the open map
    labels <- shiny::reactiveVal(list())
    # the places clicked or drawn so far, as the browser reports them
    draft <- shiny::reactiveVal(NULL)
    shiny::observeEvent(map(), {
      labels(map()$shell$labels %||% list())
      draft(NULL)
      shiny::updateRadioButtons(session, "mark", selected = "look")
    }, priority = 2)
    set_mark <- function(kind) {
      draft(NULL)
      send_map(list(mode = kind))
    }
    send_map <- function(patch) {
      session$sendCustomMessage("gram-map", list(
        id = session$ns("surface"), map_id = map()$map_id, patch = patch
      ))
    }
    shiny::observeEvent(input$mark, {
      shiny::req(map())
      set_mark(input$mark)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$label_clear, set_mark(input$mark))
    shiny::observeEvent(input$surface_draft, draft(input$surface_draft))
    change_labels <- function(change) {
      tryCatch({
        change(map()$mesh, map()$map_id)
        labels(MESH::mesh_labels(map()$mesh, map()$map_id))
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Not saved:", conditionMessage(e)),
                                type = "error", duration = 12)
        FALSE
      })
    }
    shiny::observeEvent(input$label_save, {
      shiny::req(map())
      places <- as.integer(unlist(draft()$vertices)) + 1L
      if (!identical(draft()$kind, input$mark)) places <- integer()
      least <- if (input$mark == "spot") 1L else 3L
      missing <- c(
        if (length(places) < least) {
          c(spot = "Click the place on the map first.",
            ring = "Click at least three places around the ring first.",
            region = "Draw around the region on the map first.")[[input$mark]]
        },
        if (!nzchar(trimws(input$label_name))) "Give it a name."
      )
      if (length(missing)) {
        shiny::showNotification(paste(missing, collapse = " "), type = "warning")
        return()
      }
      saved <- change_labels(function(mesh, map_id) {
        MESH::mesh_label(mesh, input$label_name, input$mark, places, map_id)
      })
      if (saved) {
        shiny::updateSelectizeInput(session, "label_name", selected = "")
        set_mark(input$mark)
      }
    })
    shiny::observeEvent(input$label_remove, {
      shiny::req(input$label_remove %in% vapply(labels(), `[[`, "", "label_id"))
      change_labels(function(mesh, map_id) {
        MESH::mesh_unlabel(mesh, input$label_remove, map_id)
      })
    })
    # Which way the patient lies: from the export, set here, or a guess
    orientation <- shiny::reactiveVal(NULL)
    shiny::observeEvent(map(), orientation(map()$shell$orientation), priority = 2)
    shiny::observeEvent(input$set_front, send_map(list(report = TRUE)))
    shiny::observeEvent(input$surface_axes, {
      shiny::req(map())
      directions <- matrix(as.double(unlist(input$surface_axes)), 3L, byrow = TRUE)
      tryCatch({
        MESH::mesh_orient(map()$mesh, directions, map()$map_id)
        orientation(list(directions = directions, source = "user"))
      }, error = function(e) {
        shiny::showNotification(paste("Not saved:", conditionMessage(e)),
                                type = "error", duration = 12)
      })
    })
    output$front <- shiny::renderUI({
      shiny::req(map())
      shiny::div(
        class = "gram-bar gram-note",
        switch(
          orientation()$source %||% "none",
          vendor = "The front of the patient comes from the export.",
          user = "The front of the patient was set by hand.",
          paste("The export does not say which way the patient faces, so AP is",
                "a guess. Turn the map to the front view, then set it.")
        ),
        shiny::actionButton(session$ns("set_front"), "This view is AP",
                            class = "btn-sm")
      )
    })
    output$labels <- shiny::renderUI({
      if (length(labels())) gm_label_list(labels(), session$ns("label_remove"))
    })
    current_shell <- shiny::reactive({
      shell <- map()$shell
      # just after a new map opens, the decisions may still be the last one's
      shiny::req(length(decided()) == nrow(shell$points))
      shell$points$decision <- decided()
      shell
    })
    choice <- shiny::reactive({
      shiny::req(map(), setting())
      gm_choice_apply(current_shell(), setting(), field_shown())
    })
    output$used <- shiny::renderUI({
      shiny::p(class = "gram-note",
               gm_choice_note(current_shell(), choice(), field_shown()))
    })

    surface_drawn <- shiny::reactiveVal(FALSE)
    # What the surface should show now
    shown <- shiny::reactive({
      limits <- c(input$low, input$high)
      if (length(limits) != 2L || anyNA(limits) || limits[[1L]] >= limits[[2L]]) {
        limits <- NULL
      }
      list(field = field_shown(), limits = limits, point = point(),
           lesions = isTRUE(input$lesions), accepted = choice()$accepted,
           rejected = isTRUE(input$rejected), values = choice()$values,
           vendor = isTRUE(choice()$vendor), reach = setting()$reach,
           labels = labels(), orientation = orientation())
    })
    # The map is sent once. After that only what changed is, so turning it
    # stays smooth and choosing a point does not send thousands again.
    sent <- new.env(parent = emptyenv())
    output$surface <- gm_render_map({
      shiny::req(map())
      want <- shiny::isolate(shown())
      shiny::isolate(surface_drawn(FALSE))
      session$onFlushed(function() surface_drawn(TRUE))
      sent$state <- want
      plot_map(
        map(), field = want$field, limits = want$limits, selected = want$point,
        lesions = want$lesions, accepted = want$accepted,
        rejected = want$rejected, reach = want$reach, labels = want$labels,
        colors = if (want$vendor) "vendor" else "points"
      )
    })
    shiny::observe({
      shiny::req(surface_drawn(), map())
      want <- shown()
      patch <- gm_map_patch(sent$state, want)
      if (length(patch)) send_map(patch)
      sent$state <- want
    })

    current <- shiny::reactive({
      shiny::req(map(), point())
      point_signal(map(), point())
    })
    output$egm <- render_gram_plot({
      shiny::req(current())
      view <- gm_read_panels(
        current(), list(begin = 0, end = current()@n_samples), resolution = "raw"
      )
      gram_plot(
        view$panels, scale = list(kind = "elapsed"), panel_height = 60,
        markers = gm_point_markers(map(), point())
      )
    })
    output$about <- shiny::renderUI({
      shiny::req(map(), point())
      at <- match(point(), map()$shell$points$point_id)
      gm_describe_point(map(), point(), decided()[at], choice()$accepted[at])
    })

    shiny::observeEvent(input$present, {
      if (is.null(current())) {
        shiny::showNotification("This point has no recording.", type = "warning")
        return()
      }
      present(current(), list(begin = 0, end = current()@n_samples),
              seq_len(min(6L, length(current()@channels))))
    })
    shiny::observeEvent(input$compare, go("Compare"))
    point
  })
}

gm_update_limits <- function(session, map, field) {
  if (is.null(field) || !field %in% gm_map_fields(map$shell)) return()
  values <- map$shell$points[[field]]
  if (!any(is.finite(values))) values <- map$shell$fields[[field]]
  limits <- gm_map_limits(field, values)
  shiny::updateNumericInput(session, "low", value = limits[[1L]])
  shiny::updateNumericInput(session, "high", value = limits[[2L]])
}

# A study is one patient with several maps, told apart by chamber and rhythm
gm_map_names <- function(index) {
  context <- function(name) {
    value <- index[[name]] %||% rep(NA_character_, nrow(index))
    # not when the map's name says it already
    said <- mapply(grepl, value, index$name, fixed = TRUE)
    ifelse(is.na(value) | said, "", value)
  }
  context <- trimws(paste(context("chamber"), context("rhythm")))
  paste0(index$name, ifelse(nzchar(context), paste0(" (", context, ")"), ""))
}

# Timing marks a map carries for one point, in seconds from its start
gm_point_markers <- function(map, point_id, offset = 0) {
  row <- map$shell$points[map$shell$points$point_id == point_id, ]
  rate <- map$recordings$points$sample_rate[
    match(point_id, map$recordings$points$point_id)
  ]
  marks <- list(
    reference_sample = c("Ref", "#2f6f9f"), lat_sample = c("LAT", "#b03a2e"),
    onset_sample = c("Onset", "#a85a22"), end_sample = c("End", "#a85a22")
  )
  rows <- lapply(intersect(names(marks), names(row)), function(name) {
    if (is.na(row[[name]])) return(NULL)
    data.frame(x = row[[name]] / rate + offset, label = marks[[name]][[1L]],
               color = marks[[name]][[2L]])
  })
  do.call(rbind, rows)
}

gm_describe_point <- function(map, point_id, decision = NA, accepted = NA) {
  row <- map$shell$points[map$shell$points$point_id == point_id, ]
  shiny::req(nrow(row) == 1L)
  said <- paste("Point", row$vendor_point_id)
  traces <- map$recordings$traces
  electrode <- traces$channel[
    traces$point_id == point_id & traces$role == "MAP BI"
  ]
  if (length(electrode)) said <- c(said, paste("recorded on", electrode[[1L]]))
  for (name in intersect(names(gm_map_labels), names(row))) {
    if (!is.na(row[[name]])) {
      said <- c(said, paste0(gm_map_labels[[name]], " ", signif(row[[name]], 3)))
    }
  }
  # a map that gives no value for the point still has one on its surface
  at <- row$nearest_vertex
  for (name in setdiff(names(map$shell$fields), names(row))) {
    value <- map$shell$fields[[name]][[at]]
    if (!is.na(value) && name %in% names(gm_map_labels)) {
      said <- c(said, paste0(gm_map_labels[[name]], " ", signif(value, 3), " on the surface"))
    }
  }
  if ("label" %in% names(row) && !is.na(row$label)) said <- c(said, row$label)
  away <- row$signed_distance
  if (length(away) && !is.na(away)) {
    said <- c(said, paste(sprintf("%.1f mm", abs(away)),
                          if (away < 0) "inside" else "outside", "the shell"))
  }
  if (decision %in% c("accept", "reject")) {
    said <- c(said, paste0(decision, "ed by hand"))
  } else if (!is.na(accepted)) {
    said <- c(said, if (accepted) "used" else "left out by the limits")
  }
  if (isFALSE(row$vendor_used)) said <- c(said, "not used in the vendor's map")
  shiny::p(class = "gram-note", paste0(paste(said, collapse = ", "), "."))
}


# compare ---------------------------------------------------------------

compareUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::conditionalPanel(
      "!output.ready", ns = ns,
      gm_empty("Open both an EP study and a map from the Library, then pick a mapping point.")
    ),
    shiny::conditionalPanel(
      "output.ready", ns = ns,
      bslib::card(
        shiny::uiOutput(ns("what")),
        shiny::div(
          class = "gram-bar",
          shiny::actionButton(ns("search_all"), "Find it in the whole study",
                              class = "btn-primary btn-sm"),
          shiny::actionButton(ns("search_view"), "Search only what the Study tab shows",
                              class = "btn-sm"),
          shiny::actionButton(ns("align"), "Line up the whole map", class = "btn-sm"),
          shiny::numericInput(ns("nudge"), NULL, 0, step = 1, width = "6rem"),
          shiny::span("ms adjustment"),
          shiny::actionButton(ns("show"), "Show in Study", class = "btn-sm"),
          shiny::actionButton(ns("present"), "Send to Present", class = "btn-sm")
        ),
        shiny::uiOutput(ns("verdict")),
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            position = "right", width = 290,
            shiny::uiOutput(ns("channel_picker")),
            shiny::strong("Agreement by lead"),
            shiny::tableOutput(ns("leads")),
            shiny::p(class = "gram-note",
                     "Correlation, map to study size, and the shift that would fit this lead best.")
          ),
          gram_plotOutput(ns("overlay"), height = "auto")
        )
      )
    )
  )
}

compareServer <- function(id, study, map, point, study_view, present) {
  shiny::moduleServer(id, function(input, output, session) {
    output$ready <- shiny::reactive({
      !is.null(study()) && !is.null(map()$recordings) && !is.null(point())
    })
    shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)
    signal <- shiny::reactive({
      shiny::req(map(), point())
      point_signal(map(), point())
    })
    match <- shiny::reactiveVal(NULL)
    # The clocks hold for every map of the patient, so they outlive a change of
    # map but not a change of study
    clock <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(study(), if (!is.null(map())) map()$mesh@path), clock(NULL),
                        ignoreNULL = FALSE, priority = 1)
    # a match is about one point in one study and dies with either
    shiny::observeEvent(list(study(), map(), point(), clock()), {
      match(if (!is.null(clock()) && !is.null(point())) {
        gm_locate_by_clock(study(), map(), point(), clock())
      })
      shiny::updateNumericInput(session, "nudge", value = 0)
    }, ignoreNULL = FALSE)
    shiny::observeEvent(input$align, {
      clock(shiny::withProgress(message = "Looking for points of this map", value = 0, {
        tryCatch(
          align_clocks(study(), map(),
                       progress = function(share) shiny::setProgress(share)),
          error = function(e) {
            shiny::showNotification(conditionMessage(e), type = "error", duration = 12)
            NULL
          }
        )
      }))
    })

    output$what <- shiny::renderUI({
      shiny::req(study(), map(), point())
      row <- map()$shell$points[map()$shell$points$point_id == point(), ]
      shiny::p(class = "gram-note", paste0(
        "Mapping point ", row$vendor_point_id, " against ", study()@stem,
        ". Black is the study and red is the map. The surface leads align them; ",
        "the electrograms do not take part."
      ))
    })

    search <- function(window) {
      if (is.null(signal())) {
        shiny::showNotification("This point has no recording.", type = "warning")
        return()
      }
      found <- shiny::withProgress(message = "Searching the study", value = 0, {
        tryCatch(
          locate_recording(study(), signal(), study_window = window,
                           progress = function(share) shiny::setProgress(share)),
          error = function(e) {
            shiny::showNotification(conditionMessage(e), type = "error", duration = 12)
            NULL
          }
        )
      })
      shiny::updateNumericInput(session, "nudge", value = 0)
      match(found)
    }
    shiny::observeEvent(input$search_all, search(NULL))
    shiny::observeEvent(input$search_view, search(study_view$window()))

    comparison <- shiny::reactive({
      shiny::req(match())
      nudge <- if (is.numeric(input$nudge) && is.finite(input$nudge)) input$nudge else 0
      tryCatch(
        compare_recordings(
          study(), signal(),
          begin = match()$begin + nudge / 1000 * study()@sample_rate
        ),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    output$verdict <- shiny::renderUI({
      if (is.null(match())) {
        return(shiny::p(class = "gram-note", if (is.null(clock())) {
          "Not matched yet."
        } else {
          "By the two clocks, this point was not recorded during this EP study file."
        }))
      }
      shiny::p(class = "gram-verdict",
               gm_verdict(match(), study()@sample_rate))
    })

    output$channel_picker <- shiny::renderUI({
      shiny::req(study(), signal())
      own <- setdiff(study()@channels,
                     study()@channels[gm_shared_leads(study(), signal())$study])
      shiny::checkboxGroupInput(
        session$ns("channels"), "Study electrograms", own,
        selected = utils::head(own, 6L)
      )
    })
    output$leads <- shiny::renderTable({
      leads <- comparison()$leads
      data.frame(Lead = leads$lead, r = leads$r, Size = leads$amplitude_ratio,
                 ms = leads$offset_ms)
    }, digits = 2)

    output$overlay <- render_gram_plot({
      both <- comparison()
      rate <- study()@sample_rate
      seconds <- both$sample / rate
      shared <- gm_shared_leads(study(), signal())
      leads <- lapply(seq_len(nrow(shared)), function(i) {
        list(label = shared$label[[i]], x = seconds,
             y = both$study[, shared$study[[i]]], y2 = both$map[, shared$map[[i]]],
             color = "#2a2520", color2 = "#d0573f")
      })
      from_map <- setdiff(seq_len(ncol(both$map)), shared$map)
      mapped <- lapply(from_map, function(i) {
        list(label = colnames(both$map)[[i]], x = seconds, y = both$map[, i],
             color = "#d0573f")
      })
      own <- intersect(input$channels, colnames(both$study))
      recorded <- lapply(own, function(name) {
        list(label = name, x = seconds, y = both$study[, name],
             color = "#2a2520")
      })
      gram_plot(
        c(leads, mapped, recorded),
        window = list(min = seconds[[1L]], max = seconds[[length(seconds)]]),
        scale = list(kind = "elapsed"), panel_height = 60,
        markers = gm_point_markers(map(), point(), offset = seconds[[1L]])
      )
    })

    shiny::observeEvent(input$show, {
      shiny::req(match())
      span <- length(comparison()$sample)
      study_view$move(match()$begin - span / 2, 2 * span)
      shiny::showNotification("The Study tab now shows this moment.", type = "message")
    })
    shiny::observeEvent(input$present, {
      shiny::req(comparison())
      both <- comparison()
      shared <- gm_shared_leads(study(), signal())
      from_map <- colnames(both$map)[setdiff(seq_len(ncol(both$map)), shared$map)]
      leads <- shared[toupper(shared$label) %in% c("II", "V1"), ]
      record <- gm_comparison_study(
        both,
        c(colnames(both$study)[leads$study], intersect(input$channels, colnames(both$study))),
        c(colnames(both$map)[leads$map], from_map),
        study()@sample_rate
      )
      present(record, list(begin = 0, end = record@n_samples),
              seq_len(min(8L, length(record@channels))))
    })
  })
}

# The search in words. Correlation alone misleads: in a regular rhythm every
# beat matches, so the runner-up decides whether the place is known.
gm_verdict <- function(match, sample_rate) {
  where <- gm_clock(match$begin / sample_rate)
  r <- formatC(match$r, format = "f", digits = 3)
  if (!is.null(match$clock)) {
    return(paste0(
      "The two clocks put this point at ", where, ", where its ECG agrees at r = ",
      r, ". ", sum(match$clock$used), " of the ", match$clock$tried,
      " recordings looked for agree on the clocks to within ",
      max(1, ceiling(2000 * match$clock$residual)), " ms."
    ))
  }
  if (match$r < 0.8) {
    return(paste0(
      "No convincing match. The best place, ", where, ", agrees only at r = ", r,
      ". These may not be the same moment, or the same patient."
    ))
  }
  if (!is.na(match$runner_up) && match$r - match$runner_up < 0.02) {
    return(paste0(
      "Matches at ", where, " (r = ", r, "), but another place agrees almost as ",
      "well (r = ", formatC(match$runner_up, format = "f", digits = 3),
      "). In a regular rhythm the ECG alone cannot tell beats apart."
    ))
  }
  paste0("Matches at ", where, " (r = ", r, "). Nowhere else comes as close.")
}


# present ---------------------------------------------------------------

gm_tools <- list(
  emphasize = list(name = "Circle", clicks = 1L),
  add_label = list(name = "Label", clicks = 1L),
  add_arrow = list(name = "Arrow", clicks = 2L),
  add_caliper = list(name = "Caliper", clicks = 2L),
  highlight = list(name = "Shade", clicks = 2L),
  zoom = list(name = "Zoom", clicks = 2L),
  focus = list(name = "Focus channel", clicks = 1L)
)

presentUI <- function(id) {
  ns <- shiny::NS(id)
  tools <- stats::setNames(names(gm_tools), vapply(gm_tools, `[[`, "", "name"))
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 390,
      shiny::selectInput(ns("tool"), "Click on the tracing to add", tools),
      shiny::textInput(ns("text"), "With this text", placeholder = "H, HV, retrograde A"),
      shiny::checkboxInput(ns("snap"), "Snap to the nearest peak", TRUE),
      shiny::uiOutput(ns("pending")),
      shiny::div(
        class = "gram-bar",
        shiny::actionButton(ns("pause"), "End step", class = "btn-sm"),
        shiny::actionButton(ns("caption"), "Caption", class = "btn-sm"),
        shiny::actionButton(ns("clear"), "Clear marks", class = "btn-sm"),
        shiny::actionButton(ns("wide"), "Zoom out", class = "btn-sm"),
        shiny::actionButton(ns("all"), "All channels", class = "btn-sm"),
        shiny::actionButton(ns("undo"), "Undo", class = "btn-sm")
      ),
      shiny::textAreaInput(ns("script"), "Script", rows = 14, width = "100%"),
      shiny::uiOutput(ns("problem")),
      shiny::div(
        class = "gram-bar",
        shiny::actionButton(ns("play"), "Play from the start", class = "btn-primary btn-sm"),
        shiny::downloadButton(ns("html"), "Web page", class = "btn-sm"),
        shiny::downloadButton(ns("svg"), "Picture (SVG)", class = "btn-sm")
      )
    ),
    shiny::conditionalPanel(
      "!output.ready", ns = ns,
      gm_empty("Use Send to Present on the Study, Map or Compare tab to bring a tracing here.")
    ),
    shiny::conditionalPanel(
      "output.ready", ns = ns,
      shiny::div(class = "gram-picking",
                 gram_tracingOutput(ns("tracing"), height = "calc(100vh - 130px)"))
    )
  )
}

presentServer <- function(id, request) {
  shiny::moduleServer(id, function(input, output, session) {
    source <- shiny::reactiveVal(NULL)
    tracing_now <- shiny::reactiveVal(NULL)
    failure <- shiny::reactiveVal(NULL)
    first_click <- shiny::reactiveVal(NULL)
    playing <- shiny::reactiveVal(0)

    output$ready <- shiny::reactive(!is.null(tracing_now()))
    shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)

    run <- function(text) {
      result <- tryCatch(
        withCallingHandlers(
          eval_tracing(text, source()),
          warning = function(w) invokeRestart("muffleWarning")
        ),
        error = function(e) e
      )
      if (inherits(result, "error")) {
        failure(conditionMessage(result))
      } else {
        failure(NULL)
        tracing_now(result)
      }
    }
    shiny::observeEvent(request(), {
      source(request()$cache)
      first_click(NULL)
      text <- gm_opening_script(request()$cache, request()$window, request()$channels)
      shiny::updateTextAreaInput(session, "script", value = text)
      run(text)
    })
    # typing runs the script too, once the typing stops
    script <- shiny::debounce(shiny::reactive(input$script), 700)
    shiny::observeEvent(script(), {
      if (!is.null(source()) && nzchar(script())) run(script())
    })

    append_line <- function(line) {
      shiny::req(source())
      text <- paste0(sub("\\s+$", "", input$script), " |>\n  ", line)
      shiny::updateTextAreaInput(session, "script", value = text)
      run(text)
    }
    words <- function() trimws(input$text %||% "")

    shiny::observeEvent(input$tool, first_click(NULL))
    shiny::observeEvent(input$tracing_point, {
      shiny::req(tracing_now())
      at <- input$tracing_point
      ref <- list(sample = at$sample, channel = at$channel)
      if (isTRUE(input$snap) && input$tool %in%
            c("emphasize", "add_label", "add_arrow", "add_caliper")) {
        ref$sample <- gm_snap(tracing_now(), ref)
      }
      if (gm_tools[[input$tool]]$clicks == 2L && is.null(first_click())) {
        first_click(ref)
        return()
      }
      line <- gm_tool_line(input$tool, first_click(), ref, words())
      if (is.null(line)) {
        shiny::showNotification("Type the text for the label first.", type = "warning")
        return()
      }
      first_click(NULL)
      append_line(line)
    })
    output$pending <- shiny::renderUI({
      if (is.null(first_click())) return(NULL)
      shiny::p(class = "gram-note", paste0(
        "First point set on ", first_click()$channel, ". Click the second."
      ))
    })

    shiny::observeEvent(input$pause, append_line("pause()"))
    shiny::observeEvent(input$caption, append_line(paste0("caption(", gm_quote(words()), ")")))
    shiny::observeEvent(input$clear, append_line("clear_marks()"))
    shiny::observeEvent(input$wide, append_line("zoom()"))
    shiny::observeEvent(input$all, append_line("focus()"))
    shiny::observeEvent(input$undo, {
      shiny::req(source())
      text <- gm_drop_last(input$script)
      shiny::updateTextAreaInput(session, "script", value = text)
      run(text)
    })

    output$problem <- shiny::renderUI({
      if (is.null(failure())) return(NULL)
      shiny::p(class = "text-danger", failure())
    })
    # Editing shows the finished state, so a new mark is seen at once. Play
    # draws the same tracing from its first step.
    from_start <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(input$play, {
      from_start(TRUE)
      playing(playing() + 1)
    })
    output$tracing <- render_gram_tracing({
      playing()
      shiny::req(tracing_now())
      start <- if (shiny::isolate(from_start())) "beginning" else "end"
      shiny::isolate(from_start(FALSE))
      gram_tracing(tracing_now(), start = start)
    })

    output$html <- shiny::downloadHandler(
      "electrogram.html",
      function(file) {
        page <- tempfile(fileext = ".html")
        save_tracing(tracing_now(), page)
        file.copy(page, file, overwrite = TRUE)
      }
    )
    output$svg <- shiny::downloadHandler(
      "electrogram.svg",
      function(file) {
        picture <- tempfile(fileext = ".svg")
        save_tracing(tracing_now(), picture)
        file.copy(picture, file, overwrite = TRUE)
      }
    )
  })
}

gm_quote <- function(text) {
  encodeString(text, quote = "\"")
}

# Duplicate labels cannot be told apart by name, so they are named by position
gm_opening_script <- function(cache, window, channels) {
  labels <- cache@channels[channels]
  named <- if (anyDuplicated(cache@channels)) {
    paste(channels, collapse = ", ")
  } else {
    paste(gm_quote(labels), collapse = ", ")
  }
  seconds <- window$begin / cache@sample_rate
  clock <- sprintf("%02d:%02d:%06.3f", as.integer(seconds %/% 3600),
                   as.integer(seconds %/% 60 %% 60), seconds %% 60)
  length <- round((window$end - window$begin) / cache@sample_rate * 1000)
  paste0(
    "tracing(\n  begin = \"", clock, "\",\n  interval = \"", length,
    " ms\",\n  channels = c(", named, ")\n) |>\n  reveal() |>\n  pause()"
  )
}

gm_tool_line <- function(tool, from, to, text) {
  point <- function(ref) {
    paste0("at(", format(ref$sample, scientific = FALSE), ", ", gm_quote(ref$channel), ")")
  }
  labelled <- if (nzchar(text)) paste0(", label = ", gm_quote(text)) else ""
  switch(
    tool,
    emphasize = paste0("emphasize(", point(to), labelled, ")"),
    add_label = if (nzchar(text)) {
      paste0("add_label(", point(to), ", ", gm_quote(text), ")")
    },
    add_arrow = paste0("add_arrow(", point(from), ", ", point(to), labelled, ")"),
    add_caliper = paste0("add_caliper(", point(from), ", ", point(to), labelled, ")"),
    highlight = paste0(
      "highlight(", format(from$sample, scientific = FALSE), ", ",
      format(to$sample, scientific = FALSE), labelled, ")"
    ),
    # the two corners: a span of time and the channels at its ends
    zoom = paste0(
      "zoom(", format(from$sample, scientific = FALSE), ", ",
      format(to$sample, scientific = FALSE), ", channels = c(",
      paste(gm_quote(unique(c(from$channel, to$channel))), collapse = ", "), "))"
    ),
    focus = paste0("focus(", gm_quote(to$channel), ")")
  )
}

# The largest deflection within 20 ms of a click, on the click's channel
gm_snap <- function(tracing, ref, reach_ms = 20) {
  reach <- reach_ms / 1000 * tracing@sample_rate
  near <- which(abs(tracing@samples - ref$sample) <= reach)
  if (length(near) == 0L) {
    return(ref$sample)
  }
  values <- tracing@values[[ref$channel]]
  tracing@samples[[near[[which.max(abs(values[near] - stats::median(values)))]]]]
}

# Take back the last verb. Parsed, not split on "|>", so a script edited by
# hand into some other shape still undoes one verb at a time; one that does not
# parse is left as it is.
gm_drop_last <- function(text) {
  parsed <- tryCatch(parse(text = text, keep.source = TRUE), error = function(e) NULL)
  if (length(parsed) != 1L) {
    return(text)
  }
  tokens <- utils::getParseData(parsed)
  pipes <- tokens[tokens$token == "PIPE", ]
  if (nrow(pipes) == 0L) {
    return(text)
  }
  last <- pipes[which.max(pipes$line1 * 1e4 + pipes$col1), ]
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  kept <- lines[seq_len(last$line1)]
  kept[[last$line1]] <- substr(kept[[last$line1]], 1L, last$col1 - 1L)
  sub("\\s+$", "", paste(kept, collapse = "\n"))
}
