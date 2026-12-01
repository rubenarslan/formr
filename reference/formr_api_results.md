# Get and Process Run Results

This is the main function for scientists. It fetches data from the API,
automatically cleans types (dates/numbers), reverses items, computes
scales, and joins everything into one dataframe.

## Usage

``` r
formr_api_results(
  run_name = .formr$run_name,
  ...,
  compute_scales = TRUE,
  join = TRUE,
  remove_test_sessions = TRUE,
  verbose = TRUE
)
```

## Arguments

- run_name:

  Name of the run. Defaults to `.formr$run_name`, which is set
  automatically when the code runs inside an OpenCPU session on
  rforms.org – so portable run code can omit this argument.

- ...:

  Filters passed to API (e.g. `surveys = c("Daily", "Intake")`,
  `session_ids = "..."`).

- compute_scales:

  Logical. Should scales (e.g. `extraversion`) be computed from items
  (e.g. `extra_1`, `extra_2`)?

- join:

  Logical. If TRUE (default), joins all surveys into one wide dataframe.

- remove_test_sessions:

  Logical. Remove the sessions that formr marks as tests (`testing` in
  [`formr_api_sessions()`](https://rubenarslan.github.io/formr/reference/formr_api_sessions.md))?
  Only if formr doesn't say which ones those are (e.g. because your API
  credential lacks the `session:read` scope) are the sessions removed
  whose code contains `"XXX"`, with a warning. Test sessions have such
  codes, but so do the participants you added with *New Named User*.

- verbose:

  Logical. Print progress messages?

## Value

With `join = TRUE`, a processed tibble with class `formr_results`. With
`join = FALSE`, a named list of processed tibbles, one per survey (plus
`shuffles` when the run has Shuffle assignments).

## Details

Joining works as in
[`formr_api_fetch_results()`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md):
when two or more surveys come back, every column except `session` gets
the survey's name as a suffix, e.g. `extraversion_intake`.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
results <- formr_api_results("my-study")
summary(results)   # what was filtered, reversed and scored

# The intake survey only, as its own tibble
intake <- formr_api_results("my-study", surveys = "intake", join = FALSE)$intake
} # }
```
