# Get or Update Run Settings

Retrieve the settings for one or more runs as a tidy data frame, or
update them by providing a named list of new values.

## Usage

``` r
formr_api_run_settings(run_name, settings = NULL, verbose = TRUE)
```

## Arguments

- run_name:

  Name of the run (or a vector of names).

- settings:

  A list of settings to update (e.g.,
  `list(public = 1, locked = TRUE)`). If NULL, returns the current
  settings.

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

- If `settings` is NULL: A data.frame/tibble with details for all
  requested runs.

- If `settings` is provided: Invisibly returns TRUE on success.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
settings <- formr_api_run_settings("my-study")
settings$title

# Change settings by passing a named list
formr_api_run_settings("my-study",
  settings = list(title = "Daily diary study", cron_active = TRUE))
} # }
```
