# Perform Action on Session(s)

Controls the flow of one or more sessions.

## Usage

``` r
formr_api_session_action(
  run_name,
  session_codes,
  action,
  position = NULL,
  verbose = TRUE,
  testing = NULL
)
```

## Arguments

- run_name:

  Name of the run.

- session_codes:

  A single code or vector of session codes.

- action:

  One of: "end_external", "toggle_testing", "move_to_position",
  "execute", "advance".

- position:

  Required only if action is "move_to_position".

- verbose:

  Logical. If TRUE (default), reports progress via
  [`message()`](https://rdrr.io/r/base/message.html).

- testing:

  Required only if action is "toggle_testing": `TRUE` makes the sessions
  test sessions, `FALSE` makes them real ones.

## Value

A logical vector indicating success for each session.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and an authenticated session.
sessions <- formr_api_sessions("my-study", active = TRUE)
waiting <- sessions$session[sessions$position == 20]

# Send everyone waiting at position 20 to position 50
formr_api_session_action("my-study", session_codes = waiting,
  action = "move_to_position", position = 50)

# Or end their current module and let them move on through the run
formr_api_session_action("my-study", session_codes = waiting,
  action = "advance")

# Mark a session as a test session
formr_api_session_action("my-study", session_codes = waiting[1],
  action = "toggle_testing", testing = TRUE)
} # }
```
