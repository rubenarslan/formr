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

  Logical. Filter out sessions marked as testing? This also drops every
  session whose code contains `"XXX"`. formr gives test sessions such
  codes, but participants created with *New Named User* get them too and
  are dropped as well. To keep them, set this to `FALSE` and remove the
  test sessions that
  [`formr_api_sessions()`](https://rubenarslan.github.io/formr/reference/formr_api_sessions.md)
  lists (see the examples).

- verbose:

  Logical. Print progress messages?

## Value

With `join = TRUE`, a processed tibble with class `formr_results`. With
`join = FALSE`, a named list of processed tibbles, one per survey (plus
`shuffles` when the run has Shuffle assignments).

Either way, when only one table comes back and it can't be matched to
one survey in the run (the survey is placed in the run twice, or
`item_names` asks for half of its items or fewer), you get that table
unprocessed, test sessions included, with a warning.

## Details

Joining works as in
[`formr_api_fetch_results()`](https://rubenarslan.github.io/formr/reference/formr_api_fetch_results.md):
when more than one table comes back (several surveys, or one survey plus
the run's Shuffle assignments), every column except `session` gets the
survey's name as a suffix, e.g. `extraversion_intake`.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
results <- formr_api_results("my-study")
summary(results)   # what was filtered, reversed and scored

# The intake survey only, as its own tibble
intake <- formr_api_results("my-study", surveys = "intake", join = FALSE)$intake

# Keep participants whose code contains "XXX"; drop test sessions by flag
results <- formr_api_results("my-study", remove_test_sessions = FALSE)
test <- formr_api_sessions("my-study", testing = TRUE, limit = 10000)
results <- results[!results$session %in% test$session, ]
} # }
```
