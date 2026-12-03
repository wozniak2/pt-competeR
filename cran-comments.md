## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Examples

Examples that need Java 21 (routing with r5r) or download open data (OpenStreetMap
extracts, GTFS timetables, GHSL rasters, Eurostat boundaries; hundreds of megabytes)
are wrapped in `\dontrun{}`. Every step after the routing runs on the shipped example
data `livorno` and is tested.

## Files

Downloads and results are written only to `tempdir()` in examples, tests and vignettes,
and otherwise to the folders given by `tools::R_user_dir()` or chosen by the user.
