# Per-request environment populated by rforms.org

An environment that the rforms.org server fills with per-request state
when R code runs inside an OpenCPU session on a formr study (for
example, in an item's value or showif, a condition, a feedback page or
the run's overview script). Useful fields the server may set:

## Usage

``` r
.formr
```

## Format

An environment.

## Value

An [environment](https://rdrr.io/r/base/environment.html) holding
per-request state in its bindings (the fields listed above). `.formr` is
a data object, not a function, so it does not itself return a value; the
rforms.org server populates these bindings before user code runs and the
environment is empty outside a formr/OpenCPU session.

## Details

- `.formr$run_name` – the name of the current run.

- `.formr$host` – the API host (e.g. `https://api.rforms.org`).

- `.formr$access_token` – a short-lived OAuth token for the request.
  These three are set only when the code contains a call to
  `formr_api_authenticate(` (see
  [`formr_api_authenticate()`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md)).

- `.formr$nr_of_participants` – the number of sessions in the run:
  everyone who has opened the study, including test sessions, people who
  left early and the current participant.

- `.formr$login_code` – the participant's login code (see
  [`login_code()`](https://rubenarslan.github.io/formr/reference/login_code.md)).
  Set only when the code contains `.formr$login_code`.

- `.formr$last_action_time` / `.formr$last_action_date` – timestamps
  used by
  [`time_passed()`](https://rubenarslan.github.io/formr/reference/time_passed.md)
  and the other shorthands.

Several user-facing functions (e.g.
[`formr_api_authenticate()`](https://rubenarslan.github.io/formr/reference/formr_api_authenticate.md),
[`formr_api_results()`](https://rubenarslan.github.io/formr/reference/formr_api_results.md),
[`formr_overview_sankey()`](https://rubenarslan.github.io/formr/reference/formr_overview_sankey.md))
default their `host` / `run_name` / `access_token` arguments to these
fields, so the same code runs unchanged locally and on a formr study.
Outside a formr session the environment is empty.
