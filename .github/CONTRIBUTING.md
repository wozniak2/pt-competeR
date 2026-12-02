# Contributing to ptcompeteR

Thank you for considering a contribution.

## Reporting problems

Open an issue with a reproducible example (see the bug report template). Please name the city, the GTFS
feeds and the OSM extract you used; most problems depend on the input data.

## Pull requests

1. Fork the repository and create a branch from `main`.
2. Keep functions in the existing style: exported functions start with `pc_`, are documented with
   roxygen2 (markdown) and qualify calls to other packages with `pkg::fun()`.
3. Add or update tests in `tests/testthat/` for any change in behaviour.
4. Run `roxygen2::roxygenise()` and `R CMD check` (or `devtools::check()`) before opening the pull
   request, and add a line to `NEWS.md`.

## Validation against the reference study

`dev/` holds the scripts that rerun the Poznań case study and compare the results with the published
analysis. Changes that affect routing, surfaces or the typology should report the effect on that
comparison (`dev/poznan_full.R`).

Please note that this project follows a [Code of Conduct](../CODE_OF_CONDUCT.md).
