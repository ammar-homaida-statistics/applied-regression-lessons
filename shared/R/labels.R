# labels.R — read the app UI labels (single source: shared/labels.csv).
# Inside an app, the build script has copied labels.csv into the app's R/ folder.

read_labels <- function(file = file.path("R", "labels.csv"), lang = "en") {
  d <- utils::read.csv(file, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  if (!lang %in% names(d)) stop("No column '", lang, "' in ", file)
  stats::setNames(d[[lang]], d$key)
}
