# One colour per catheter, so the eye can group channels without reading labels.
# Matching is on how EP labs name channels ("CS 1-2", "HIS D", "ABL p", "RVA");
# anything unrecognised, and the surface leads, stay ink. Colours are from
# inst/brand/_brand.yml.
gm_channel_color <- function(labels) {
  rules <- c(
    "^(ABL|MAP|ROV|20[AB]|M[0-9])" = "#b03a2e",
    "^HIS"                         = "#a85a22",
    "^(CS|CORONARY)"               = "#2f6f9f",
    "^(RV|RVA|RVOT)"               = "#6a589a",
    "^(HRA|RA|LA|CRISTA|TA|LASSO|PV|HALO)" = "#4c6a58",
    "^(ART|ABP|STIM)"              = "#8c7a5a"
  )
  colors <- rep("#2a2520", length(labels))
  for (rule in names(rules)) {
    colors[grepl(rule, toupper(labels))] <- rules[[rule]]
  }
  colors
}
