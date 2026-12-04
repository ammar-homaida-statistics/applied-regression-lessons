# Tests for shared/R

testthat files named `test-*.R`. Every displayed formula and every estimator identity
(e.g. Ridge(0) = OLS, Liu(1) = OLS, Liu-type(k, 0) = Ridge(k)) gets a numerical test.

Run from the project root:

```r
for (f in list.files("shared/R", "\\.[Rr]$", full.names = TRUE)) source(f)
testthat::test_dir("shared/tests/testthat")
```
