# 

# Design Documentation

## Introduction

This vignette is the design plan and blueprint for the package. It is
organized into multiple developmental **arms** — the load-bearing parts
of the project. Each arm is drawn as a Mermaid flowchart box listing its
functions, sitting right above the stubs it describes.

By using this document as a developmental *blueprint*, we can quickly
see how the package was put together and the reasoning.

The set-up is that for each family of functions in the arm of the
project, we are setting up a function stubs that describe the signature
and general purpose, without having it completed. This helps to make
sure the needed components for this project are available.

The stubs are aggregated in a Mermaid diagram to serve as a visual map
of progress. If the content is blue, it currently is implemented, and if
it is orange, it is planned but not yet implemented.

### Goal

[gram](https://shah-in-boots.github.io/gram/) explores, annotates, and
presents cardiac electrophysiology studies.
[EGM](https://shah-in-boots.github.io/EGM/) owns vendor import and
WFDB-compatible signal/annotation I/O.
[gram](https://shah-in-boots.github.io/gram/) starts after normalization
to WFDB and does not duplicate the raw signal.

### Arms of the project

1.  Data Backend
2.  Visualization Engine
3.  Annotation Interaction
4.  Mark-up and Presentation

``` mermaid
%%| uses mermaid.scss preferences for the boxes so the colors can be branded
flowchart LR
    EGM["EGM + WFDB<br/>vendor import<br/>range I/O"]:::implemented
    Backend["Data Backend<br/>study handle<br/>overview cache"]:::implemented
    Viz["Visualization Engine<br/>uPlot explorer"]:::implemented
    Annot["Annotation Interaction<br/>schema; query; edit"]:::planned
    Bookmarks["Bookmarks<br/>saved view state"]:::planned
    Presentation["Mark-up and Presentation<br/>tracing grammar; anime.js; export"]:::planned

    EGM --> Backend
    Backend --> Viz
    Backend --> Annot
    Annot --> Viz
    Viz --> Bookmarks
    Bookmarks --> Presentation
    Annot --> Presentation
```

## Data Backend

``` mermaid
flowchart LR
    EGMIO["EGM I/O<br/>read_signal()<br/>read_annotation()<br/>write_annotation()"]:::implemented
    GramBackend["{gram} data backend<br/>study_cache()<br/>build_overview()<br/>read_viewport()"]:::implemented

    EGMIO --> GramBackend
```

### Study handle

The study cache or handle contains paths, header metadata, record
fingerprint, cache manifest, and annotation-layer metadata. It is
referential only, and introduces an `S7` class called `StudyCache`.

``` r

# Read header and locate sidecars; do not read the signal.
study_cache <- function(path, cache_dir = NULL, annotators = NULL, ...) {
  # implemented in R/cache.R
}

# Stream the WFDB record in fixed-size chunks and build derived tiers.
build_overview <- function(
  cache,
  chunk_seconds = 60,
  format = c("parquet", "rds"),
  rebuild = FALSE
) {
  # implemented in R/overview.R
}

# Return only the samples needed for a viewport; `window` is in samples.
read_viewport <- function(
  cache,
  window,
  channels = NULL,
  width_px = NULL,
  resolution = c("auto", "raw", "overview")
) {
  # implemented in R/overview.R
}
```

``` json
{ "backend": "plotly",
  "spec":    { "...exactly what the library wants, built by gm_build_plotly_spec()..." },
  "labels":  ["I", "HIS D", "CS 1-2"],
  "window":  {"min": 12.5, "max": 22.5},
  "extent":  {"min": 0,    "max": 9787.464} }
```

## Visualization Engine

``` mermaid
flowchart LR
    Viewport["read_viewport()<br/>raw and overview tiers"]:::implemented
    Panels["panels<br/>gm_read_panels()<br/>backend neutral, in R"]:::implemented
    Widget["widget<br/>gram_plot()<br/>picks the backend"]:::implemented
    Uplot["uPlot<br/>gm_build_uplot_spec(); view_uplot()<br/>backend-uplot.R"]:::implemented
    Plotly["plotly.js<br/>gm_build_plotly_spec(); view_plotly()<br/>backend-plotly.R"]:::implemented
    Harness["Harness<br/>gram_harness(); gm_zoom_window()<br/>sweep speed; zoom; pan"]:::implemented
    StudyExplorer["Study explorer<br/>explore_study()<br/>view_segment()"]:::planned

    Viewport --> Panels
    Panels --> Widget
    Widget --> Uplot
    Widget --> Plotly
    Uplot --> Harness
    Plotly --> Harness
    Harness --> StudyExplorer
```

uPlot is the canvas renderer, not the data backend. Its numeric x-scale,
`setScale()`, `setData()`, hooks, and chart synchronization fit this use
case; its input must remain viewport-sized. See the [uPlot API
documentation](https://github.com/leeoniya/uPlot/blob/master/docs/README.md).

### Sweep speed

Zoom is a sweep speed, not a scale factor. A paper electrogram runs at
so many millimetres per second: 25 mm/s is the surface ECG convention,
and the EP lab reads at 100 mm/s, stepping through 25, 50, 100, 200 and
400 mm/s. On screen the millimetre is a count of CSS pixels, 96 per inch
by the CSS reference pixel (CSS Values and Units Module Level 3, §5.2),
so a plot `width_px` wide at sweep `s` shows
`width_px / (px_per_mm * s)` seconds. The harness turns a sweep into a
window that way, keeping the centre of the window on screen, and
[`read_viewport()`](https://shah-in-boots.github.io/gram/reference/read_viewport.md)
picks the tier for it as for any other window. A drag-zoom stays free;
the status line reports the effective sweep of whatever is drawn, so the
two are measured in the same terms. Which tier a sweep lands on follows
from the plot width: at 977 Hz across roughly 1200 px of plot, 100 mm/s
and faster read raw signal, 50 mm/s and slower read the first overview
level. The reference pixel is nominal. A display denser than 96 px per
inch draws every sweep short by the same factor, and `px_per_mm` on
[`gram_harness()`](https://shah-in-boots.github.io/gram/reference/gram_harness.md)
is the calibration knob; the adapter reports the width of the drawing
area, not the element, so the y axis does not eat into the sweep. Gain,
in mm/mV, is the y-axis analogue and is not yet handled.

``` r

# Read a window and return the widget. `window` is in samples, the same
# currency read_viewport() and normalize_selection() speak, so a selection made
# in the viewer feeds straight back. Defaults to the whole record, which at a
# coarse tier is the study navigator.
view_uplot <- function(cache, window = NULL, channels = NULL, width_px = 1200, ...) {
  # implemented in R/backend-uplot.R
}

# The same twelve lines with backend = "plotly"; the parallel is the point.
view_plotly <- function(cache, window = NULL, channels = NULL, width_px = 1200, ...) {
  # implemented in R/backend-plotly.R
}

# The widget and its payload; nothing here belongs to one renderer.
gram_plot <- function(panels, window = NULL, extent = NULL,
                      backend = c("uplot", "plotly"), ...) {
  # implemented in R/backend-plot.R
}

# Server-backed explorer: R services viewport and annotation requests.
explore_study <- function(study, channels = NULL, annotators = NULL, ...) {
  # TODO
}

# Standalone widget for an already-materialized window; no dynamic disk reads.
view_segment <- function(x, annotations = NULL, ...) {
  # TODO
}
```

## Annotation Interaction

``` mermaid
flowchart LR
    AnnotIO["EGM annotation I/O<br/>annotation_table()<br/>read_annotation()<br/>write_annotation()"]:::implemented
    Schema["Annotation schema<br/>archetypes<br/>channel scope<br/>snap rules"]:::planned
    Review["Review and navigate<br/>query; jump<br/>add; move; save"]:::planned
    Bookmarks["Bookmarks<br/>saved view state"]:::planned

    AnnotIO --> Schema
    Schema --> Review
    Review --> Bookmarks
```

### Logical model

The UI depends on a richer logical model than a hard-coded list of QRS
symbols. The model is adapted to/from
[EGM](https://shah-in-boots.github.io/EGM/) annotation tables.

| Field | Purpose |
|----|----|
| `id` | Stable identity across edits |
| `code` | Schema-defined type: `QRS`, `A`, `H`, `V`, `stim`, … |
| `sample`, `end_sample` | Point or span in canonical coordinates |
| `channel` | Header channel id; missing/zero means study-wide |
| `source` | Imported, algorithm, user, or named annotator |
| `group_id` | Relate pulses/deflections to an episode or beat |
| `attributes` | Typed schema-defined values |

Annotation schemas are user-supplied and versioned. Each archetype
defines: code, label, point/span/group geometry, channel scope, style,
allowed attributes, and optional snap rule (`none`, peak, trough,
maximum absolute slope).

Programmed stimulation should be a span/group with child stimulus marks
and attributes such as site and coupling intervals. This supports useful
filtering; hundreds of unrelated ticks do not.

``` r

annotation_schema <- function(definition) {
  # TODO: validate and register archetypes
}

load_annotations <- function(study, annotator, schema = NULL) {
  # TODO
}

query_annotations <- function(x, window = NULL, channel = NULL,
                              code = NULL, source = NULL, ...) {
  # TODO
}

save_annotations <- function(x, annotator, overwrite = FALSE) {
  # TODO: write a new EGM/WFDB annotator atomically
}
```

Interaction requirements:

- Filter by type, channel, source, group attributes, tags, and time
  range.
- Jump next/previous; select from a result list; show event density when
  zoomed out.
- Add, select, drag, delete, and reclassify; channel inferred from
  clicked panel.
- Snapping reads raw signal around the candidate sample, never an
  overview tier.
- Optimistic browser movement; R confirms canonical sample/channel
  state.
- Undo/redo within a session; unsaved-change indicator; explicit save.
- Imported/detector annotator is immutable by default. Save review as a
  new name.
- Reopening the saved annotator reproduces the edited sample and channel
  exactly.

WFDB remains the interoperable exchange layer. If stable ids, spans,
relations, or audit metadata cannot round-trip through WFDB fields,
store them in a versioned companion sidecar rather than silently packing
semantics into `aux`. Finalize that mapping only after the intracardiac
archetypes are supplied.

### Bookmarks

A bookmark is a **saved view**, not copied signal data: record
fingerprint, sample range, channel order, gains, visible annotation
layers, label, notes, and tags. It appears in navigation like an event
and is the input to
[`tracing()`](https://shah-in-boots.github.io/gram/reference/tracing.md).

``` r

bookmark_view <- function(study, window, label = NULL, state = NULL, ...) {
  # TODO
}

list_bookmarks <- function(study, filter = NULL) {
  # TODO
}
```

## Mark-up and Presentation

``` mermaid
flowchart LR
    TracingGrammar["R tracing grammar<br/>tracing(); caliper()<br/>arrow(); emphasize(); reveal()"]:::planned
    SvgCompiler["SVG compiler<br/>one coordinate space<br/>explicit final state"]:::planned
    AnimeJs["anime.js v4<br/>timeline<br/>interpolation; playback"]:::planned
    Exports["Exports<br/>SVG; PDF<br/>HTML; later GIF/video"]:::planned

    TracingGrammar --> SvgCompiler
    SvgCompiler --> AnimeJs
    SvgCompiler --> Exports
    AnimeJs --> Exports
```

Exploration and presentation use different renderers. uPlot/canvas
prioritizes latency; short selected segments can be rendered as SVG for
precise print and cross-channel markup. Both consume the same samples,
annotations, and bookmark state.

### Grammar

Workspace for what to design for grammar. Series of examples to
organize.

- Add H to mark His
- Add point on specific channel (snap to peak)
- dV/dt marker
- arrows from one channel to another (highlight activation sequence)
- vertical square or rectangle to highlight region
- vertical stripe through entire plot

### Animation engine: anime.js

**Decision: use anime.js v4.** It is a good fit for this layer:

- MIT licensed and small enough to vendor with the htmlwidget; no CDN
  required.
- Animates SVG attributes, DOM properties, and JavaScript values.
- [`createTimeline()`](https://animejs.com/documentation/timeline/)
  supports ordered and concurrent steps, labels, timers, callbacks, and
  nested timelines.
- Playback methods provide play, pause, restart, reverse, and seek
  controls.
- [SVG helpers](https://animejs.com/documentation/svg/) support line
  drawing, motion paths, and later morphing.

Responsibility boundary:

- `gram_scene`: semantic objects, timing, and explicit final state.
- SVG compiler: traces, arrows, calipers, labels, and channel layout.
- anime.js: interpolation and timeline playback only.
- Exporter: SVG/PDF from the explicit final state; animated HTML from
  the same scene plus anime.js.

This boundary keeps the R grammar stable if the JavaScript runtime
changes. It also ensures a print still does not depend on replaying an
animation to discover where its elements finish.

| Tracing operation  | anime.js compilation         |
|--------------------|------------------------------|
| reveal trace/arrow | SVG drawable from `0` to `1` |

Vendor one pinned anime.js v4 build under `inst/htmlwidgets/lib/`. Keep
selectors, timeline positions, and anime.js option names inside the
compiler rather than in the public R object.

``` r

tracing <- function(x, ...) {
  # TODO: create from a bookmark or explicit study window; returns a tracing object
  # Creates a S7 Tracing object
}

# Example of annotation
add_marker <- function(x, from, to, label = NULL, ...) {
  # TODO
  # Generic for adding objects: arrows, dots, letters, etc
}

emphasize <- function(x, target, ...) {
  # TODO
}

render_tracing <- function(x, format = c("svg", "pdf"), ...) {
  # TODO
}

animate_tracing <- function(x, autoplay = TRUE, controls = TRUE, ...) {
  # TODO: compile the scene timeline to an anime.js-backed htmlwidget
}
```

## Introduction

This vignette is the design plan and blueprint for the package. It is
organized into multiple developmental **arms** — the load-bearing parts
of the project. Each arm is drawn as a Mermaid flowchart box listing its
functions, sitting right above the stubs it describes.

By using this document as a developmental *blueprint*, we can quickly
see how the package was put together and the reasoning.

The set-up is that for each family of functions in the arm of the
project, we are setting up a function stubs that describe the signature
and general purpose, without having it completed. This helps to make
sure the needed components for this project are available.

The stubs are aggregated in a Mermaid diagram to serve as a visual map
of progress. If the content is blue, it currently is implemented, and if
it is orange, it is planned but not yet implemented.

### Goal

[gram](https://shah-in-boots.github.io/gram/) explores, annotates, and
presents cardiac electrophysiology studies.
[EGM](https://shah-in-boots.github.io/EGM/) owns vendor import and
WFDB-compatible signal/annotation I/O.
[gram](https://shah-in-boots.github.io/gram/) starts after normalization
to WFDB and does not duplicate the raw signal.

### Arms of the project

1.  Data Backend
2.  Visualization Engine
3.  Annotation Interaction
4.  Mark-up and Presentation

``` mermaid
%%| uses mermaid.scss preferences for the boxes so the colors can be branded
flowchart LR
    EGM["EGM + WFDB<br/>vendor import<br/>range I/O"]:::implemented
    Backend["Data Backend<br/>study handle<br/>overview cache"]:::implemented
    Viz["Visualization Engine<br/>uPlot explorer"]:::implemented
    Annot["Annotation Interaction<br/>schema; query; edit"]:::planned
    Bookmarks["Bookmarks<br/>saved view state"]:::planned
    Presentation["Mark-up and Presentation<br/>tracing grammar; anime.js; export"]:::planned

    EGM --> Backend
    Backend --> Viz
    Backend --> Annot
    Annot --> Viz
    Viz --> Bookmarks
    Bookmarks --> Presentation
    Annot --> Presentation
```

## Data Backend

``` mermaid
flowchart LR
    EGMIO["EGM I/O<br/>read_signal()<br/>read_annotation()<br/>write_annotation()"]:::implemented
    GramBackend["{gram} data backend<br/>study_cache()<br/>build_overview()<br/>read_viewport()"]:::implemented

    EGMIO --> GramBackend
```

### Study handle

The study cache or handle contains paths, header metadata, record
fingerprint, cache manifest, and annotation-layer metadata. It is
referential only, and introduces an `S7` class called `StudyCache`.

``` r

# Read header and locate sidecars; do not read the signal.
study_cache <- function(path, cache_dir = NULL, annotators = NULL, ...) {
  # implemented in R/cache.R
}

# Stream the WFDB record in fixed-size chunks and build derived tiers.
build_overview <- function(
  cache,
  chunk_seconds = 60,
  format = c("parquet", "rds"),
  rebuild = FALSE
) {
  # implemented in R/overview.R
}

# Return only the samples needed for a viewport; `window` is in samples.
read_viewport <- function(
  cache,
  window,
  channels = NULL,
  width_px = NULL,
  resolution = c("auto", "raw", "overview")
) {
  # implemented in R/overview.R
}
```

``` json
{ "backend": "plotly",
  "spec":    { "...exactly what the library wants, built by gm_build_plotly_spec()..." },
  "labels":  ["I", "HIS D", "CS 1-2"],
  "window":  {"min": 12.5, "max": 22.5},
  "extent":  {"min": 0,    "max": 9787.464} }
```

## Visualization Engine

``` mermaid
flowchart LR
    Viewport["read_viewport()<br/>raw and overview tiers"]:::implemented
    Panels["panels<br/>gm_read_panels()<br/>backend neutral, in R"]:::implemented
    Widget["widget<br/>gram_plot()<br/>picks the backend"]:::implemented
    Uplot["uPlot<br/>gm_build_uplot_spec(); view_uplot()<br/>backend-uplot.R"]:::implemented
    Plotly["plotly.js<br/>gm_build_plotly_spec(); view_plotly()<br/>backend-plotly.R"]:::implemented
    Harness["Harness<br/>gram_harness(); gm_zoom_window()<br/>sweep speed; zoom; pan"]:::implemented
    StudyExplorer["Study explorer<br/>explore_study()<br/>view_segment()"]:::planned

    Viewport --> Panels
    Panels --> Widget
    Widget --> Uplot
    Widget --> Plotly
    Uplot --> Harness
    Plotly --> Harness
    Harness --> StudyExplorer
```

uPlot is the canvas renderer, not the data backend. Its numeric x-scale,
`setScale()`, `setData()`, hooks, and chart synchronization fit this use
case; its input must remain viewport-sized. See the [uPlot API
documentation](https://github.com/leeoniya/uPlot/blob/master/docs/README.md).

### Sweep speed

Zoom is a sweep speed, not a scale factor. A paper electrogram runs at
so many millimetres per second: 25 mm/s is the surface ECG convention,
and the EP lab reads at 100 mm/s, stepping through 25, 50, 100, 200 and
400 mm/s. On screen the millimetre is a count of CSS pixels, 96 per inch
by the CSS reference pixel (CSS Values and Units Module Level 3, §5.2),
so a plot `width_px` wide at sweep `s` shows
`width_px / (px_per_mm * s)` seconds. The harness turns a sweep into a
window that way, keeping the centre of the window on screen, and
[`read_viewport()`](https://shah-in-boots.github.io/gram/reference/read_viewport.md)
picks the tier for it as for any other window. A drag-zoom stays free;
the status line reports the effective sweep of whatever is drawn, so the
two are measured in the same terms. Which tier a sweep lands on follows
from the plot width: at 977 Hz across roughly 1200 px of plot, 100 mm/s
and faster read raw signal, 50 mm/s and slower read the first overview
level. The reference pixel is nominal. A display denser than 96 px per
inch draws every sweep short by the same factor, and `px_per_mm` on
[`gram_harness()`](https://shah-in-boots.github.io/gram/reference/gram_harness.md)
is the calibration knob; the adapter reports the width of the drawing
area, not the element, so the y axis does not eat into the sweep. Gain,
in mm/mV, is the y-axis analogue and is not yet handled.

``` r

# Read a window and return the widget. `window` is in samples, the same
# currency read_viewport() and normalize_selection() speak, so a selection made
# in the viewer feeds straight back. Defaults to the whole record, which at a
# coarse tier is the study navigator.
view_uplot <- function(cache, window = NULL, channels = NULL, width_px = 1200, ...) {
  # implemented in R/backend-uplot.R
}

# The same twelve lines with backend = "plotly"; the parallel is the point.
view_plotly <- function(cache, window = NULL, channels = NULL, width_px = 1200, ...) {
  # implemented in R/backend-plotly.R
}

# The widget and its payload; nothing here belongs to one renderer.
gram_plot <- function(panels, window = NULL, extent = NULL,
                      backend = c("uplot", "plotly"), ...) {
  # implemented in R/backend-plot.R
}

# Server-backed explorer: R services viewport and annotation requests.
explore_study <- function(study, channels = NULL, annotators = NULL, ...) {
  # TODO
}

# Standalone widget for an already-materialized window; no dynamic disk reads.
view_segment <- function(x, annotations = NULL, ...) {
  # TODO
}
```

## Annotation Interaction

``` mermaid
flowchart LR
    AnnotIO["EGM annotation I/O<br/>annotation_table()<br/>read_annotation()<br/>write_annotation()"]:::implemented
    Schema["Annotation schema<br/>archetypes<br/>channel scope<br/>snap rules"]:::planned
    Review["Review and navigate<br/>query; jump<br/>add; move; save"]:::planned
    Bookmarks["Bookmarks<br/>saved view state"]:::planned

    AnnotIO --> Schema
    Schema --> Review
    Review --> Bookmarks
```

### Logical model

The UI depends on a richer logical model than a hard-coded list of QRS
symbols. The model is adapted to/from
[EGM](https://shah-in-boots.github.io/EGM/) annotation tables.

| Field | Purpose |
|----|----|
| `id` | Stable identity across edits |
| `code` | Schema-defined type: `QRS`, `A`, `H`, `V`, `stim`, … |
| `sample`, `end_sample` | Point or span in canonical coordinates |
| `channel` | Header channel id; missing/zero means study-wide |
| `source` | Imported, algorithm, user, or named annotator |
| `group_id` | Relate pulses/deflections to an episode or beat |
| `attributes` | Typed schema-defined values |

Annotation schemas are user-supplied and versioned. Each archetype
defines: code, label, point/span/group geometry, channel scope, style,
allowed attributes, and optional snap rule (`none`, peak, trough,
maximum absolute slope).

Programmed stimulation should be a span/group with child stimulus marks
and attributes such as site and coupling intervals. This supports useful
filtering; hundreds of unrelated ticks do not.

``` r

annotation_schema <- function(definition) {
  # TODO: validate and register archetypes
}

load_annotations <- function(study, annotator, schema = NULL) {
  # TODO
}

query_annotations <- function(x, window = NULL, channel = NULL,
                              code = NULL, source = NULL, ...) {
  # TODO
}

save_annotations <- function(x, annotator, overwrite = FALSE) {
  # TODO: write a new EGM/WFDB annotator atomically
}
```

Interaction requirements:

- Filter by type, channel, source, group attributes, tags, and time
  range.
- Jump next/previous; select from a result list; show event density when
  zoomed out.
- Add, select, drag, delete, and reclassify; channel inferred from
  clicked panel.
- Snapping reads raw signal around the candidate sample, never an
  overview tier.
- Optimistic browser movement; R confirms canonical sample/channel
  state.
- Undo/redo within a session; unsaved-change indicator; explicit save.
- Imported/detector annotator is immutable by default. Save review as a
  new name.
- Reopening the saved annotator reproduces the edited sample and channel
  exactly.

WFDB remains the interoperable exchange layer. If stable ids, spans,
relations, or audit metadata cannot round-trip through WFDB fields,
store them in a versioned companion sidecar rather than silently packing
semantics into `aux`. Finalize that mapping only after the intracardiac
archetypes are supplied.

### Bookmarks

A bookmark is a **saved view**, not copied signal data: record
fingerprint, sample range, channel order, gains, visible annotation
layers, label, notes, and tags. It appears in navigation like an event
and is the input to
[`tracing()`](https://shah-in-boots.github.io/gram/reference/tracing.md).

``` r

bookmark_view <- function(study, window, label = NULL, state = NULL, ...) {
  # TODO
}

list_bookmarks <- function(study, filter = NULL) {
  # TODO
}
```

## Mark-up and Presentation

``` mermaid
flowchart LR
    TracingGrammar["R tracing grammar<br/>tracing(); caliper()<br/>arrow(); emphasize(); reveal()"]:::planned
    SvgCompiler["SVG compiler<br/>one coordinate space<br/>explicit final state"]:::planned
    AnimeJs["anime.js v4<br/>timeline<br/>interpolation; playback"]:::planned
    Exports["Exports<br/>SVG; PDF<br/>HTML; later GIF/video"]:::planned

    TracingGrammar --> SvgCompiler
    SvgCompiler --> AnimeJs
    SvgCompiler --> Exports
    AnimeJs --> Exports
```

Exploration and presentation use different renderers. uPlot/canvas
prioritizes latency; short selected segments can be rendered as SVG for
precise print and cross-channel markup. Both consume the same samples,
annotations, and bookmark state.

### Grammar

Workspace for what to design for grammar. Series of examples to
organize.

- Add H to mark His
- Add point on specific channel (snap to peak)
- dV/dt marker
- arrows from one channel to another (highlight activation sequence)
- vertical square or rectangle to highlight region
- vertical stripe through entire plot

### Animation engine: anime.js

**Decision: use anime.js v4.** It is a good fit for this layer:

- MIT licensed and small enough to vendor with the htmlwidget; no CDN
  required.
- Animates SVG attributes, DOM properties, and JavaScript values.
- [`createTimeline()`](https://animejs.com/documentation/timeline/)
  supports ordered and concurrent steps, labels, timers, callbacks, and
  nested timelines.
- Playback methods provide play, pause, restart, reverse, and seek
  controls.
- [SVG helpers](https://animejs.com/documentation/svg/) support line
  drawing, motion paths, and later morphing.

Responsibility boundary:

- `gram_scene`: semantic objects, timing, and explicit final state.
- SVG compiler: traces, arrows, calipers, labels, and channel layout.
- anime.js: interpolation and timeline playback only.
- Exporter: SVG/PDF from the explicit final state; animated HTML from
  the same scene plus anime.js.

This boundary keeps the R grammar stable if the JavaScript runtime
changes. It also ensures a print still does not depend on replaying an
animation to discover where its elements finish.

| Tracing operation  | anime.js compilation         |
|--------------------|------------------------------|
| reveal trace/arrow | SVG drawable from `0` to `1` |

Vendor one pinned anime.js v4 build under `inst/htmlwidgets/lib/`. Keep
selectors, timeline positions, and anime.js option names inside the
compiler rather than in the public R object.

``` r

tracing <- function(x, ...) {
  # TODO: create from a bookmark or explicit study window; returns a tracing object
  # Creates a S7 Tracing object
}

# Example of annotation
add_marker <- function(x, from, to, label = NULL, ...) {
  # TODO
  # Generic for adding objects: arrows, dots, letters, etc
}

emphasize <- function(x, target, ...) {
  # TODO
}

render_tracing <- function(x, format = c("svg", "pdf"), ...) {
  # TODO
}

animate_tracing <- function(x, autoplay = TRUE, controls = TRUE, ...) {
  # TODO: compile the scene timeline to an anime.js-backed htmlwidget
}
```

## Introduction

This vignette is the design plan and blueprint for the package. It is
organized into multiple developmental **arms** — the load-bearing parts
of the project. Each arm is drawn as a Mermaid flowchart box listing its
functions, sitting right above the stubs it describes.

By using this document as a developmental *blueprint*, we can quickly
see how the package was put together and the reasoning.

The set-up is that for each family of functions in the arm of the
project, we are setting up a function stubs that describe the signature
and general purpose, without having it completed. This helps to make
sure the needed components for this project are available.

The stubs are aggregated in a Mermaid diagram to serve as a visual map
of progress. If the content is blue, it currently is implemented, and if
it is orange, it is planned but not yet implemented.

### Goal

[gram](https://shah-in-boots.github.io/gram/) explores, annotates, and
presents cardiac electrophysiology studies.
[EGM](https://shah-in-boots.github.io/EGM/) owns vendor import and
WFDB-compatible signal/annotation I/O.
[gram](https://shah-in-boots.github.io/gram/) starts after normalization
to WFDB and does not duplicate the raw signal.

### Arms of the project

1.  Data Backend
2.  Visualization Engine
3.  Annotation Interaction
4.  Mark-up and Presentation

``` mermaid
%%| uses mermaid.scss preferences for the boxes so the colors can be branded
flowchart LR
    EGM["EGM + WFDB<br/>vendor import<br/>range I/O"]:::implemented
    Backend["Data Backend<br/>study handle<br/>overview cache"]:::implemented
    Viz["Visualization Engine<br/>uPlot explorer"]:::implemented
    Annot["Annotation Interaction<br/>schema; query; edit"]:::planned
    Bookmarks["Bookmarks<br/>saved view state"]:::planned
    Presentation["Mark-up and Presentation<br/>tracing grammar; anime.js; export"]:::planned

    EGM --> Backend
    Backend --> Viz
    Backend --> Annot
    Annot --> Viz
    Viz --> Bookmarks
    Bookmarks --> Presentation
    Annot --> Presentation
```

## Data Backend

``` mermaid
flowchart LR
    EGMIO["EGM I/O<br/>read_signal()<br/>read_annotation()<br/>write_annotation()"]:::implemented
    GramBackend["{gram} data backend<br/>study_cache()<br/>build_overview()<br/>read_viewport()"]:::implemented

    EGMIO --> GramBackend
```

### Study handle

The study cache or handle contains paths, header metadata, record
fingerprint, cache manifest, and annotation-layer metadata. It is
referential only, and introduces an `S7` class called `StudyCache`.

``` r

# Read header and locate sidecars; do not read the signal.
study_cache <- function(path, cache_dir = NULL, annotators = NULL, ...) {
  # implemented in R/cache.R
}

# Stream the WFDB record in fixed-size chunks and build derived tiers.
build_overview <- function(
  cache,
  chunk_seconds = 60,
  format = c("parquet", "rds"),
  rebuild = FALSE
) {
  # implemented in R/overview.R
}

# Return only the samples needed for a viewport; `window` is in samples.
read_viewport <- function(
  cache,
  window,
  channels = NULL,
  width_px = NULL,
  resolution = c("auto", "raw", "overview")
) {
  # implemented in R/overview.R
}
```

``` json
{ "backend": "plotly",
  "spec":    { "...exactly what the library wants, built by gm_build_plotly_spec()..." },
  "labels":  ["I", "HIS D", "CS 1-2"],
  "window":  {"min": 12.5, "max": 22.5},
  "extent":  {"min": 0,    "max": 9787.464} }
```

## Visualization Engine

``` mermaid
flowchart LR
    Viewport["read_viewport()<br/>raw and overview tiers"]:::implemented
    Panels["panels<br/>gm_read_panels()<br/>backend neutral, in R"]:::implemented
    Widget["widget<br/>gram_plot()<br/>picks the backend"]:::implemented
    Uplot["uPlot<br/>gm_build_uplot_spec(); view_uplot()<br/>backend-uplot.R"]:::implemented
    Plotly["plotly.js<br/>gm_build_plotly_spec(); view_plotly()<br/>backend-plotly.R"]:::implemented
    Harness["Harness<br/>gram_harness(); gm_zoom_window()<br/>sweep speed; zoom; pan"]:::implemented
    StudyExplorer["Study explorer<br/>explore_study()<br/>view_segment()"]:::planned

    Viewport --> Panels
    Panels --> Widget
    Widget --> Uplot
    Widget --> Plotly
    Uplot --> Harness
    Plotly --> Harness
    Harness --> StudyExplorer
```

uPlot is the canvas renderer, not the data backend. Its numeric x-scale,
`setScale()`, `setData()`, hooks, and chart synchronization fit this use
case; its input must remain viewport-sized. See the [uPlot API
documentation](https://github.com/leeoniya/uPlot/blob/master/docs/README.md).

### Sweep speed

Zoom is a sweep speed, not a scale factor. A paper electrogram runs at
so many millimetres per second: 25 mm/s is the surface ECG convention,
and the EP lab reads at 100 mm/s, stepping through 25, 50, 100, 200 and
400 mm/s. On screen the millimetre is a count of CSS pixels, 96 per inch
by the CSS reference pixel (CSS Values and Units Module Level 3, §5.2),
so a plot `width_px` wide at sweep `s` shows
`width_px / (px_per_mm * s)` seconds. The harness turns a sweep into a
window that way, keeping the centre of the window on screen, and
[`read_viewport()`](https://shah-in-boots.github.io/gram/reference/read_viewport.md)
picks the tier for it as for any other window. A drag-zoom stays free;
the status line reports the effective sweep of whatever is drawn, so the
two are measured in the same terms. Which tier a sweep lands on follows
from the plot width: at 977 Hz across roughly 1200 px of plot, 100 mm/s
and faster read raw signal, 50 mm/s and slower read the first overview
level. The reference pixel is nominal. A display denser than 96 px per
inch draws every sweep short by the same factor, and `px_per_mm` on
[`gram_harness()`](https://shah-in-boots.github.io/gram/reference/gram_harness.md)
is the calibration knob; the adapter reports the width of the drawing
area, not the element, so the y axis does not eat into the sweep. Gain,
in mm/mV, is the y-axis analogue and is not yet handled.

``` r

# Read a window and return the widget. `window` is in samples, the same
# currency read_viewport() and normalize_selection() speak, so a selection made
# in the viewer feeds straight back. Defaults to the whole record, which at a
# coarse tier is the study navigator.
view_uplot <- function(cache, window = NULL, channels = NULL, width_px = 1200, ...) {
  # implemented in R/backend-uplot.R
}

# The same twelve lines with backend = "plotly"; the parallel is the point.
view_plotly <- function(cache, window = NULL, channels = NULL, width_px = 1200, ...) {
  # implemented in R/backend-plotly.R
}

# The widget and its payload; nothing here belongs to one renderer.
gram_plot <- function(panels, window = NULL, extent = NULL,
                      backend = c("uplot", "plotly"), ...) {
  # implemented in R/backend-plot.R
}

# Server-backed explorer: R services viewport and annotation requests.
explore_study <- function(study, channels = NULL, annotators = NULL, ...) {
  # TODO
}

# Standalone widget for an already-materialized window; no dynamic disk reads.
view_segment <- function(x, annotations = NULL, ...) {
  # TODO
}
```

## Annotation Interaction

``` mermaid
flowchart LR
    AnnotIO["EGM annotation I/O<br/>annotation_table()<br/>read_annotation()<br/>write_annotation()"]:::implemented
    Schema["Annotation schema<br/>archetypes<br/>channel scope<br/>snap rules"]:::planned
    Review["Review and navigate<br/>query; jump<br/>add; move; save"]:::planned
    Bookmarks["Bookmarks<br/>saved view state"]:::planned

    AnnotIO --> Schema
    Schema --> Review
    Review --> Bookmarks
```

### Logical model

The UI depends on a richer logical model than a hard-coded list of QRS
symbols. The model is adapted to/from
[EGM](https://shah-in-boots.github.io/EGM/) annotation tables.

| Field | Purpose |
|----|----|
| `id` | Stable identity across edits |
| `code` | Schema-defined type: `QRS`, `A`, `H`, `V`, `stim`, … |
| `sample`, `end_sample` | Point or span in canonical coordinates |
| `channel` | Header channel id; missing/zero means study-wide |
| `source` | Imported, algorithm, user, or named annotator |
| `group_id` | Relate pulses/deflections to an episode or beat |
| `attributes` | Typed schema-defined values |

Annotation schemas are user-supplied and versioned. Each archetype
defines: code, label, point/span/group geometry, channel scope, style,
allowed attributes, and optional snap rule (`none`, peak, trough,
maximum absolute slope).

Programmed stimulation should be a span/group with child stimulus marks
and attributes such as site and coupling intervals. This supports useful
filtering; hundreds of unrelated ticks do not.

``` r

annotation_schema <- function(definition) {
  # TODO: validate and register archetypes
}

load_annotations <- function(study, annotator, schema = NULL) {
  # TODO
}

query_annotations <- function(x, window = NULL, channel = NULL,
                              code = NULL, source = NULL, ...) {
  # TODO
}

save_annotations <- function(x, annotator, overwrite = FALSE) {
  # TODO: write a new EGM/WFDB annotator atomically
}
```

Interaction requirements:

- Filter by type, channel, source, group attributes, tags, and time
  range.
- Jump next/previous; select from a result list; show event density when
  zoomed out.
- Add, select, drag, delete, and reclassify; channel inferred from
  clicked panel.
- Snapping reads raw signal around the candidate sample, never an
  overview tier.
- Optimistic browser movement; R confirms canonical sample/channel
  state.
- Undo/redo within a session; unsaved-change indicator; explicit save.
- Imported/detector annotator is immutable by default. Save review as a
  new name.
- Reopening the saved annotator reproduces the edited sample and channel
  exactly.

WFDB remains the interoperable exchange layer. If stable ids, spans,
relations, or audit metadata cannot round-trip through WFDB fields,
store them in a versioned companion sidecar rather than silently packing
semantics into `aux`. Finalize that mapping only after the intracardiac
archetypes are supplied.

### Bookmarks

A bookmark is a **saved view**, not copied signal data: record
fingerprint, sample range, channel order, gains, visible annotation
layers, label, notes, and tags. It appears in navigation like an event
and is the input to
[`tracing()`](https://shah-in-boots.github.io/gram/reference/tracing.md).

``` r

bookmark_view <- function(study, window, label = NULL, state = NULL, ...) {
  # TODO
}

list_bookmarks <- function(study, filter = NULL) {
  # TODO
}
```

## Mark-up and Presentation

``` mermaid
flowchart LR
    TracingGrammar["R tracing grammar<br/>tracing(); caliper()<br/>arrow(); emphasize(); reveal()"]:::planned
    SvgCompiler["SVG compiler<br/>one coordinate space<br/>explicit final state"]:::planned
    AnimeJs["anime.js v4<br/>timeline<br/>interpolation; playback"]:::planned
    Exports["Exports<br/>SVG; PDF<br/>HTML; later GIF/video"]:::planned

    TracingGrammar --> SvgCompiler
    SvgCompiler --> AnimeJs
    SvgCompiler --> Exports
    AnimeJs --> Exports
```

Exploration and presentation use different renderers. uPlot/canvas
prioritizes latency; short selected segments can be rendered as SVG for
precise print and cross-channel markup. Both consume the same samples,
annotations, and bookmark state.

### Grammar

Workspace for what to design for grammar. Series of examples to
organize.

- Add H to mark His
- Add point on specific channel (snap to peak)
- dV/dt marker
- arrows from one channel to another (highlight activation sequence)
- vertical square or rectangle to highlight region
- vertical stripe through entire plot

### Animation engine: anime.js

**Decision: use anime.js v4.** It is a good fit for this layer:

- MIT licensed and small enough to vendor with the htmlwidget; no CDN
  required.
- Animates SVG attributes, DOM properties, and JavaScript values.
- [`createTimeline()`](https://animejs.com/documentation/timeline/)
  supports ordered and concurrent steps, labels, timers, callbacks, and
  nested timelines.
- Playback methods provide play, pause, restart, reverse, and seek
  controls.
- [SVG helpers](https://animejs.com/documentation/svg/) support line
  drawing, motion paths, and later morphing.

Responsibility boundary:

- `gram_scene`: semantic objects, timing, and explicit final state.
- SVG compiler: traces, arrows, calipers, labels, and channel layout.
- anime.js: interpolation and timeline playback only.
- Exporter: SVG/PDF from the explicit final state; animated HTML from
  the same scene plus anime.js.

This boundary keeps the R grammar stable if the JavaScript runtime
changes. It also ensures a print still does not depend on replaying an
animation to discover where its elements finish.

| Tracing operation  | anime.js compilation         |
|--------------------|------------------------------|
| reveal trace/arrow | SVG drawable from `0` to `1` |

Vendor one pinned anime.js v4 build under `inst/htmlwidgets/lib/`. Keep
selectors, timeline positions, and anime.js option names inside the
compiler rather than in the public R object.

``` r

tracing <- function(x, ...) {
  # TODO: create from a bookmark or explicit study window; returns a tracing object
  # Creates a S7 Tracing object
}

# Example of annotation
add_marker <- function(x, from, to, label = NULL, ...) {
  # TODO
  # Generic for adding objects: arrows, dots, letters, etc
}

emphasize <- function(x, target, ...) {
  # TODO
}

render_tracing <- function(x, format = c("svg", "pdf"), ...) {
  # TODO
}

animate_tracing <- function(x, autoplay = TRUE, controls = TRUE, ...) {
  # TODO: compile the scene timeline to an anime.js-backed htmlwidget
}
```
