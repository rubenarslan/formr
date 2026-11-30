# Upload File(s) to Run

Uploads local file(s) to the run. Accepts a single file path, a vector
of file paths, or a directory path (which will upload all files within
that directory).

## Usage

``` r
formr_api_upload_file(run_name, path, verbose = TRUE)
```

## Arguments

- run_name:

  Name of the run.

- path:

  Local path to the file, a vector of paths, or a directory path.

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

Invisibly returns a list of server responses.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
formr_api_upload_file("my-study", "stimuli/face_01.png")

# Every file in a local folder
formr_api_upload_file("my-study", "stimuli")
} # }
```
