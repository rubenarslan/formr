# List files attached to a run

Returns a data frame of all files uploaded to a specific run, including
their public URLs and timestamps.

## Usage

``` r
formr_api_files(run_name, verbose = TRUE)
```

## Arguments

- run_name:

  Name of the run.

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

A data.frame containing: id, name, path, url, created, modified.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
files <- formr_api_files("my-study")
files[, c("name", "url")]   # use the url to show a file in your study
} # }
```
