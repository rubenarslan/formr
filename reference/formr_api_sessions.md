# List Sessions in a Run

Returns a tidy data frame of sessions. Can either list all sessions
(with filtering) or fetch specific sessions by their codes.

## Usage

``` r
formr_api_sessions(
  run_name,
  session_codes = NULL,
  active = NULL,
  testing = NULL,
  limit = 1000,
  offset = 0,
  verbose = TRUE
)
```

## Arguments

- run_name:

  Name of the run.

- session_codes:

  Optional. A character vector of session codes to fetch specific
  details for. If provided, `active`, `limit`, and `offset` are ignored.

- active:

  Filter: TRUE for ongoing, FALSE for finished, NULL for all.

- testing:

  Filter: TRUE for test sessions, FALSE for real users, NULL for all.

- limit:

  Pagination limit (default 1000). The server returns at most 10,000
  sessions per request, newest first.

- offset:

  Pagination offset (default 0).

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

A combined tibble of session states and details.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
sessions <- formr_api_sessions("my-study")

# Real participants who have not finished yet, and where they are
ongoing <- formr_api_sessions("my-study", active = TRUE, testing = FALSE)
table(ongoing$position)

# Details for particular participants
formr_api_sessions("my-study", session_codes = ongoing$session[1:2])
} # }
```
