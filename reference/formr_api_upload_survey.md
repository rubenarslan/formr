# Upload/Update Survey

Uploads a survey structure.

## Usage

``` r
formr_api_upload_survey(
  file_path = NULL,
  google_sheet_url = NULL,
  verbose = TRUE
)
```

## Arguments

- file_path:

  Path to a local file.

- google_sheet_url:

  Google Sheet URL.

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

Invisibly the server response; called to upload or update a survey from
a local file or Google Sheet.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
# The survey is named after the file: this creates or updates "diary"
formr_api_upload_survey(file_path = "surveys/diary.xlsx")

# Or import a Google Sheet (link sharing on); the survey takes the
# sheet's name
formr_api_upload_survey(
  google_sheet_url = "https://docs.google.com/spreadsheets/d/YOUR_SHEET_ID/edit")
} # }
```
