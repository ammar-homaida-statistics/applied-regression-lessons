# Applied Regression Analysis: From OLS to Shrinkage Estimators

A bilingual (English / Arabic) course in applied regression, from simple linear regression to ridge, Liu and Liu-type estimators under multicollinearity. Each lesson is written in Quarto, rendered as a web page and a PDF, and paired with an interactive R Shiny app that runs in the browser (Shinylive).

Author: Ammar Homaida, PhD (Statistics).
Status: under construction.

## Repository layout

| Path | Contents |
|---|---|
| `_quarto.yml` | Quarto website configuration (navbar, sidebars) |
| `index.qmd` | Landing page (language choice) |
| `en/`, `ar/` | Lessons, exercises and solutions; identical file names in both |
| `apps/NN-name/app.R` | One standalone Shiny app per lesson (UI in English) |
| `shared/R/` | Estimator and helper functions: the single source of truth for lessons and apps |
| `shared/tests/` | Unit tests for `shared/R/` (testthat) |
| `shared/labels.csv` | App UI labels |
| `shared/glossary.csv` | Master English–Arabic–Turkish glossary |
| `data/` | Datasets, with sources and licences in `data/README.md` |
| `tools/` | Build and check scripts |

A `tr/` folder (Turkish) is reserved for later.

## Building (from the project root)

```sh
Rscript tools/build-apps.R            # copy shared code into apps/*/R/
Rscript tools/build-apps.R --export   # ... and export apps with Shinylive to site-apps/
Rscript tools/check-languages.R       # compare en/ and ar/
quarto render                         # build the site into _site/
```

Folders `apps/*/R/`, `site-apps/` and `_site/` are generated and not committed.

## Licence

- Text, figures and exercises: [CC BY-SA 4.0](LICENSE)
- Code: [MIT](LICENSE-CODE)
