# Lower-level API Result Fetcher

Fetches raw results. Advanced users can use this if they want completely
raw data without any type coercion or processing.

## Usage

``` r
formr_api_fetch_results(
  run_name = .formr$run_name,
  surveys = NULL,
  session_ids = NULL,
  item_names = NULL,
  join = FALSE
)
```

## Arguments

- run_name:

  Name of the run. Defaults to `.formr$run_name`, which is set
  automatically when the code runs inside an OpenCPU session on
  rforms.org.

- surveys:

  Optional character vector of survey names to filter by.

- session_ids:

  Optional character vector of session codes to filter by. The server
  matches every code that starts with one of them.

- item_names:

  Optional character vector of item names to filter by.

- join:

  Logical. If TRUE, joins the results into a single data frame by
  `session` (see Details for the column names).

## Value

With `join = FALSE` (the default), a tibble if one survey table came
back (e.g. because you named one survey), with the Shuffle assignments,
if there are any, as its attribute `"shuffles"`. Otherwise a named list
of tibbles, one per survey, plus `shuffles` if there are Shuffle
assignments. With `join = TRUE`, a single tibble.

## Details

The server sends one table per survey in the run (or per survey named in
`surveys`; a survey without the requested items comes back empty), and a
table of Shuffle assignments once anyone has passed a Shuffle. Each
survey table has a row for each time a participant was given that survey
(a diary filled out 14 times gives 14 rows with the same `session`),
with the columns `session`, `created`, `current_position` and the items.
Test sessions are included.

When two or more survey tables come back, `join = TRUE` adds the
survey's name as a suffix to every column except `session` (`mood`
becomes `mood_diary`, `created` becomes `created_diary`), not only to
names that occur in several surveys. Shuffle assignments are joined as
columns named after the Shuffle's position, such as `shuffle_20`.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
diary <- formr_api_fetch_results("my-study", surveys = "diary",
  item_names = c("mood", "sleep_hours"))
mean(diary$mood, na.rm = TRUE)

# Everything, joined by session: in a run with several surveys, every
# column gets the survey's name as a suffix
all <- formr_api_fetch_results("my-study", join = TRUE)
grep("_intake$", names(all), value = TRUE)
} # }
```
