# Apps

One standalone Shiny app per lesson: `apps/NN-name/app.R` (UI in English, labels from `shared/labels.csv`).

Workflow:

1. Write `apps/NN-name/app.R`.
2. `Rscript tools/build-apps.R` copies `shared/R/*.R` and `shared/labels.csv` into `apps/NN-name/R/` (generated, git-ignored).
3. Test: `shiny::runApp("apps/NN-name")`.
4. `Rscript tools/build-apps.R --export` exports all apps to `site-apps/` for the website.
