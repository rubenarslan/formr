# Get Survey Structure (Items)

Retrieves the item table for a survey. Can return a tibble (JSON) or
download the original Excel file (XLSX).

## Usage

``` r
formr_api_survey_structure(survey_name, format = "json", file_path = NULL)
```

## Arguments

- survey_name:

  The name of the survey.

- format:

  The format to retrieve: "json" (default) or "xlsx".

- file_path:

  Optional. Required if format is "xlsx".

## Value

In JSON mode (the default) a tibble of the survey's items; in `xlsx`
mode invisibly the `file_path` written.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
items <- formr_api_survey_structure("intake")
items[, c("type", "name", "label")]

# Download the item table as an Excel file
formr_api_survey_structure("intake", format = "xlsx",
  file_path = file.path(tempdir(), "intake.xlsx"))
} # }
```
