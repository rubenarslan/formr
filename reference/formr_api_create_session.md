# Create Session(s)

Creates one or more sessions. If `codes` is NULL, one random session is
created. If `codes` is provided, tries to create sessions with those
specific codes.

## Usage

``` r
formr_api_create_session(
  run_name,
  codes = NULL,
  testing = FALSE,
  verbose = TRUE
)
```

## Arguments

- run_name:

  Name of the run.

- codes:

  Character vector of codes. If NULL, creates one random code.

- testing:

  Logical. Mark these sessions as testing?

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

Invisibly the API response: a list with the created `sessions` and, for
any that failed, an `errors` data.frame to inspect.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
# One test session with a random code
res <- formr_api_create_session("my-study", testing = TRUE)
res$sessions

# Sessions with codes of your own. They must match the instance's pattern
# for session codes (by default: 64 letters, digits, -, _ or ~).
codes <- replicate(3, paste(sample(c(letters, LETTERS, 0:9), 64,
  replace = TRUE), collapse = ""))
formr_api_create_session("my-study", codes = codes)
} # }
```
