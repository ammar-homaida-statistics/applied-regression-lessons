#!/usr/bin/env Rscript
# build-apps.R — copy shared code into every app, optionally export with Shinylive.
#
# Single source of truth: shared/R/*.R and shared/labels.csv.
# They are copied into apps/NN-name/R/ (git-ignored, generated; never edit by hand).
# Shiny auto-sources the R/ subfolder of an app.
#
# Usage, from the project root:
#   Terminal:        Rscript tools/build-apps.R [--export]
#   RStudio Console: source("tools/build-apps.R")            # sync only
#                    do_export <- TRUE; source("tools/build-apps.R")   # sync + export
# --export (or do_export <- TRUE) also exports all apps with Shinylive to site-apps/.

if (interactive()) {
  if (!exists("do_export")) do_export <- FALSE
} else {
  do_export <- "--export" %in% commandArgs(trailingOnly = TRUE)
}

if (!file.exists("_quarto.yml")) stop("Run this script from the project root.")

shared_r <- list.files("shared/R", pattern = "\\.[Rr]$", full.names = TRUE)
labels   <- "shared/labels.csv"
if (!file.exists(labels)) stop("Missing ", labels)

app_dirs <- list.dirs("apps", recursive = FALSE)
app_dirs <- app_dirs[file.exists(file.path(app_dirs, "app.R"))]

if (length(app_dirs) == 0L) {
  message("No apps found (expected apps/NN-name/app.R). Nothing to do.")
  app_dirs <- character(0)
  do_export <- FALSE
}

# 1. Sync ---------------------------------------------------------------
for (d in app_dirs) {
  target <- file.path(d, "R")
  unlink(target, recursive = TRUE)          # remove stale copies first
  dir.create(target)
  ok <- file.copy(c(shared_r, labels), target, overwrite = TRUE)
  if (!all(ok)) stop("Copy failed for ", d)
  message(sprintf("Synced %d R file(s) + labels.csv -> %s", length(shared_r), target))
}

# 2. Export -------------------------------------------------------------
if (do_export) {
  if (!requireNamespace("shinylive", quietly = TRUE))
    stop("Package 'shinylive' is not installed.")
  out <- "site-apps"
  dir.create(out, showWarnings = FALSE)
  for (d in app_dirs) {
    message("Exporting ", d, " -> ", file.path(out, basename(d)))
    shinylive::export(d, out, subdir = basename(d))
  }
  message("Done. site-apps/ is copied into _site/ by Quarto (see _quarto.yml: resources).")
}
