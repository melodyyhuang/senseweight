## Test environments

* local R installation (Windows), R 4.6.1
* ubuntu-latest (on GitHub Actions), (devel)
* ubuntu-latest (on GitHub Actions), (release)
* ubuntu-latest (on GitHub Actions), (old release 1)
* macOS-latest (on GitHub Actions), (release)
* Windows-latest (on GitHub Actions), (release)
* Windows (on Winbuilder), (devel and release)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Additional notes

* This adds `MASS` to the SUGGESTS field and uses `MASS` via `survey::calibrate()`
  only after checking that `MASS` is available in examples and vignettes.
