# labels.R — read the app UI labels (single source: shared/labels.csv).
# Inside an app, the build script has copied labels.csv into the app's R/ folder.
# encoding = "UTF-8" marks the strings as UTF-8 without converting them to the
# native encoding, so labels with symbols (x₀, β₁, R²) also load in a C locale.

read_labels <- function(file = file.path("R", "labels.csv"), lang = "en") {
  d <- utils::read.csv(file, encoding = "UTF-8", stringsAsFactors = FALSE)
  names(d) <- sub("^X\\.U\\.FEFF\\.", "", names(d))   # tolerate a BOM
  if (!lang %in% names(d)) stop("No column '", lang, "' in ", file)
  stats::setNames(d[[lang]], d$key)
}
