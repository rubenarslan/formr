# Delete file(s) from a run

Removes file attachment(s) from the run. Accepts a single filename, a
vector of filenames, or a local directory path (which will delete files
on the server that match the names of the files in the local directory).

## Usage

``` r
formr_api_delete_file(run_name, file_name, verbose = TRUE)
```

## Arguments

- run_name:

  Name of the run.

- file_name:

  The name of the file(s) to delete (e.g. "image.png"), or a local
  directory path.

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

Invisibly `TRUE`; called to delete the named file(s) from the run.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
formr_api_delete_file("my-study", "face_01.png")

# Delete the files on the server that have the names of those in a
# local folder
formr_api_delete_file("my-study", "stimuli")
} # }
```
