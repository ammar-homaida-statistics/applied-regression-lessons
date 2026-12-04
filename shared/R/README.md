# shared/R

Estimator and helper functions used by the lessons **and** the apps (single source of truth).

- One topic per file, e.g. `ols.R`, `ridge.R`, `liu.R`.
- Base R and matrix algebra only, unless a package is confirmed to run in webR.
- Every `.R` file here is copied into `apps/*/R/` by `tools/build-apps.R`. Do not edit those copies.
- Tests live in `shared/tests/testthat/`, not here, so they are not copied into the apps.
