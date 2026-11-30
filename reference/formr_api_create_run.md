# Create a new run

Creates one or more new runs on the server. Prints a confirmation
message with the public link for each.

## Usage

``` r
formr_api_create_run(name, verbose = TRUE)
```

## Arguments

- name:

  A character vector of names for the new runs (must be unique).

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

Invisibly returns a data frame containing the `name` and `link` of the
created runs.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
formr_api_create_run("my-study")

# Several runs at once; the result holds each run's public link
new_runs <- formr_api_create_run(c("my-study-pilot", "my-study-main"))
new_runs$link
} # }
```
