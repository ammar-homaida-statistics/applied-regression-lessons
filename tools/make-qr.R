#!/usr/bin/env Rscript
# make-qr.R — make the QR code images for the PDF app blocks.
#
# One PNG per app: shared/images/qr-NN-name.png, pointing to the app's web
# address on the course site. The images are committed to the repository,
# so rendering (locally and in GitHub Actions) does not need 'qrcode'.
# Run again only when an app is added or the site address changes.
#
# Usage, from the project root:
#   RStudio Console: source("tools/make-qr.R")
# Needs the package 'qrcode' (once: install.packages("qrcode")).

if (!file.exists("_quarto.yml")) stop("Run this script from the project root.")
if (!requireNamespace("qrcode", quietly = TRUE))
  stop('Install the package first: install.packages("qrcode")')

site <- paste0("https://ammar-homaida-statistics.github.io/",
               "applied-regression-lessons/site-apps/")

apps <- basename(list.dirs("apps", recursive = FALSE))
apps <- apps[grepl("^[0-9]{2}-", apps) & apps != "00-test" &
             file.exists(file.path("apps", apps, "app.R"))]
if (length(apps) == 0L) stop("No apps found (expected apps/NN-name/app.R).")

dir.create(file.path("shared", "images"), showWarnings = FALSE, recursive = TRUE)

for (a in apps) {
  url <- paste0(site, a, "/")
  out <- file.path("shared", "images", paste0("qr-", a, ".png"))
  qr  <- qrcode::qr_code(url, ecl = "M")   # medium error correction
  grDevices::png(out, width = 600, height = 600)
  op <- graphics::par(mar = rep(0, 4))
  plot(qr)
  graphics::par(op)
  grDevices::dev.off()
  message("Wrote ", out, "  ->  ", url)
}
