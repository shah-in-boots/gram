
<!-- README.md is generated from README.Rmd. Please edit that file -->

# gram

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![CRAN
status](https://www.r-pkg.org/badges/version/gram)](https://CRAN.R-project.org/package=gram)
[![R-CMD-check](https://github.com/shah-in-boots/gram/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/shah-in-boots/gram/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/shah-in-boots/gram/graph/badge.svg)](https://app.codecov.io/gh/shah-in-boots/gram)
<!-- badges: end -->

The goal of gram is to let you pull up an electrophysiology study, look at the
signals and the electroanatomical map together, and build a tracing worth
teaching from.

It stands on two other packages: [EGM](https://github.com/shah-in-boots/EGM)
reads the recordings, and [MESH](https://github.com/shah-in-boots/MESH) reads
the maps.

## Installation

``` r
# install.packages("pak")
pak::pak("shah-in-boots/gram", dependencies = TRUE)
```

## Try it

``` r
library(gram)

# your own studies
gram_app("~/data")

# or about 30 MB of public data
gram_app(demo_studies())
```

The app has five tabs.

- **Library** lists what is in the folder: WFDB records, LabSystem Pro,
  CardioLab and MUSE exports, and CARTO 3, EnSite and ARGO maps.
- **Study** scrolls and zooms a multichannel recording.
- **Map** shows the surface and the electrograms behind each mapping point.
- **Compare** finds a mapping point's moment in the EP study from the surface
  leads the two share, and lays the signals over each other. It can also line
  up the clocks of the two systems, which places every point of the map at once.
- **Present** builds a teaching tracing a step at a time, by clicking on it or
  by writing the script.

Your data folder is only read. Converted copies go to
`tools::R_user_dir("gram", "cache")`; they hold patient data if your studies
do.

## The grammar

``` r
study |>
  tracing(begin = "00:03:10", interval = "2 seconds", channels = c("II", "HIS d")) |>
  reveal() |>
  pause() |>
  add_caliper(at(185640, "HIS d"), at(185683, "HIS d"), label = "HV") |>
  pause() |>
  zoom(185500, 185900) |>
  save_tracing("hv.html")
```

Each `pause()` ends a step. The saved page plays in any browser, with the arrow
keys, and needs no network.
