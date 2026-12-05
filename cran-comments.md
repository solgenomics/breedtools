## Resubmission

This is a new submission (breedtools 0.3.0). An earlier version (0.1.0,
November 2026) was not accepted: its examples and tests failed on Windows
because `run_breedbase_variance_check(export = TRUE)` wrote file names
containing `|` and `:`. In this version:

* Export file names contain only characters allowed on every system.
* The package has been checked on Linux, Windows (R-release and R-devel)
  and macOS, with the results below.
* Examples were shortened so that none takes more than about 1.5 s
  locally.

## Test environments

* Local: Ubuntu Linux, R 4.6.1 (`R CMD check --as-cran`)
* win-builder: R-release 4.6.2 (Status: 1 NOTE, the one below)
* win-builder: R-devel (Status: 1 NOTE, the one below)
* macOS builder: R-release (Status: OK)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

* Possibly misspelled words in DESCRIPTION: Federer, Raghavarao, Piepho,
  Mohring, Hartley, Hartley's, Fmax, "et al." and "latinized". These are
  author names cited with their methods, the name of Hartley's Fmax test,
  "et al." in a citation, and "latinized" (a standard term for latinized
  row-column designs). They are spelled correctly.

## Notes for reviewers

* Functions that connect to a 'Breedbase' server (`breedbase_login()`,
  `save_breedbase()`, `save_breedbase_images()` and the other `breedbase_*`
  and `save_breedbase_*` functions) need a live server and an account, so
  their examples are in `\dontrun{}`. Their tests use mocked HTTP responses
  ('httr2') and do not access the internet.
