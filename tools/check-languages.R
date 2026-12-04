#!/usr/bin/env Rscript
# check-languages.R — compare the language folders.
#
# Reports
#   MISSING   a .qmd file present in one language folder but not in another
#   OUTDATED  a translation last changed before its English source
# "Last changed" = time of the last git commit for a clean tracked file;
# file modification time for untracked or locally modified files.
#
# Usage, from the project root:
#   Terminal:        Rscript tools/check-languages.R [--strict]
#   RStudio Console: source("tools/check-languages.R")
# --strict: exit status 1 if anything is MISSING (for CI; ignored in an interactive session)

strict <- !interactive() && "--strict" %in% commandArgs(trailingOnly = TRUE)

if (!file.exists("_quarto.yml")) stop("Run this script from the project root.")

src   <- "en"
langs <- c("en", "ar")   # add "tr" when the Turkish version starts (course plan §6)

list_qmd <- function(lang) sort(list.files(lang, pattern = "\\.qmd$", recursive = TRUE))

git_out <- function(...) {
  out <- tryCatch(suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE)),
                  error = function(e) character(0))
  if (!is.null(attr(out, "status"))) character(0) else out
}

last_change <- function(path) {
  modified <- git_out("status", "--porcelain", "--", shQuote(path))
  committed <- git_out("log", "-1", "--format=%ct", "--", shQuote(path))
  if (length(modified) == 0L && length(committed) == 1L && nzchar(committed))
    return(as.numeric(committed))
  as.numeric(file.mtime(path))
}

files     <- lapply(setNames(langs, langs), list_qmd)
all_files <- sort(unique(unlist(files)))
n_missing <- 0L
n_old     <- 0L

for (f in all_files) {
  have <- vapply(langs, function(l) f %in% files[[l]], logical(1))
  if (!all(have)) {
    n_missing <- n_missing + 1L
    cat(sprintf("MISSING   %-45s not in: %s\n", f, paste(langs[!have], collapse = ", ")))
  }
}

for (f in files[[src]]) {
  t_src <- last_change(file.path(src, f))
  for (l in setdiff(langs, src)) {
    if (f %in% files[[l]] && last_change(file.path(l, f)) < t_src) {
      n_old <- n_old + 1L
      cat(sprintf("OUTDATED  %s/%s changed before %s/%s\n", l, f, src, f))
    }
  }
}

cat(sprintf("\n%d file(s) checked: %d missing, %d possibly outdated.\n",
            length(all_files), n_missing, n_old))
if (strict && n_missing > 0L) quit(save = "no", status = 1)
