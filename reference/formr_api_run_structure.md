# Get or Update Run Structure (Run Units)

Export the current run structure as a list (GET) or replace it by
importing a JSON file (PUT).

## Usage

``` r
formr_api_run_structure(
  run_name,
  structure_json_path = NULL,
  file = NULL,
  verbose = TRUE
)
```

## Arguments

- run_name:

  Name of the run.

- structure_json_path:

  Optional path to a JSON file to IMPORT (PUT) structure. If provided,
  the function uploads this file to the server.

- file:

  Optional path to save the DOWNLOADED (GET) structure as a .json file.
  This ensures a perfect 1:1 backup of the server configuration.

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

- GET (default): A `formr_run_structure` object (list) for inspection.

- GET (file provided): Invisibly returns the file path.

- PUT: Invisibly returns TRUE on success.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
structure <- formr_api_run_structure("my-study")
vapply(structure$units, function(unit) unit$type, character(1))

# Save an exact copy as JSON, edit it, then replace the run's modules with it
json_file <- file.path(tempdir(), "my-study.json")
formr_api_run_structure("my-study", file = json_file)
formr_api_run_structure("my-study", structure_json_path = json_file)
} # }
```
