# kntnr (development version)

# kntnr 0.5.0

* `kntn_records()` and `kntn_record()` now handle records and subtable rows with heterogeneous fields (missing fields across rows) as well as empty record sets and nested-field edge cases (#27, #33).
* `FILE` fields now parse the `size` column as numeric instead of character (#27, #33).
* `kntn_records()` now encodes the `fields` query parameter as indexed parameters (`fields[0]`, `fields[1]`, ...) to match the Kintone API specification, and errors if `fields` is not a character vector without `NA` (#21, #31).
* `kntn_records()` now properly stops pagination early when `as = "list"` or `as = "text"`, and avoids stripping `limit`/`offset` clauses inside quoted string literals or adjacent to field names (#26, #32).
* `kntn_unnest()` no longer uses defunct `purrr::when()` and `purrr::rerun()` (@hadley, #18).
* `kntn_records(..., as = "data.frame")` and parsed `FILE` fields now always return tibbles (#15, #16).

# kntnr 0.4.4

* Fix errors on the CRAN check.

# kntnr 0.4.3

* Fix compatibility problem with dplyr v1.0.0.

# kntnr 0.4.2

* Fix compatibility problem with tidyr v1.0.0.

# kntnr 0.4.1

## Breaking changes

* `kntn_file()` loses `app` argument, as app ID is not needed for File API.

## Minor changes

* Improve performance.
* Fix compatibility problems with dplyr >0.7.

# kntnr 0.4.0

* First release.
