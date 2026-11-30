# Authenticate with formr

Connects to the API. If no credentials are provided, the auto-pickup
chain is: the package's hidden `.formr` env (set automatically when the
code runs inside an OpenCPU session on rforms.org), then the
calling-frame chain (for legacy injectors that wrote bare locals into
the wrapper scope), then the keyring.

## Usage

``` r
formr_api_authenticate(
  host = "https://rforms.org",
  client_id = NULL,
  client_secret = NULL,
  access_token = NULL,
  account = NULL,
  verbose = TRUE
)
```

## Arguments

- host:

  API Base URL. Defaults to `.formr$host` when running on rforms.org,
  otherwise `"https://rforms.org"`.

- client_id:

  OAuth Client ID.

- client_secret:

  OAuth Client Secret.

- access_token:

  Direct Access Token.

- account:

  Optional string identifier for multiple accounts on the same host.

- verbose:

  Logical. If TRUE (default), reports success via
  [`message()`](https://rdrr.io/r/base/message.html).

## Value

Invisibly `NULL`; called for its side effect of obtaining and caching an
OAuth access token (errors on failure).

## Details

Inside a formr study, the server fills `.formr` with a token only if the
study owner's account has API access (admin level 2) and the R code
itself contains a call to `formr_api_authenticate(` (an item's value or
showif, a condition, a label, a feedback or email body). A call that
only appears inside a function from the study's R Functions does not
count, and email subjects and push notifications never get a token.
Without a token, the call stops with "No credentials found". The token
is limited to the current run and to the scopes
`user:read session:read session:write run:read data:read`, expires after
180 seconds and is deleted as soon as the request is answered. See
[`vignette("run-r-inside-your-study", package = "formr")`](https://rubenarslan.github.io/formr/articles/run-r-inside-your-study.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: needs a live formr server and API credentials.
# Once: store the credential created at admin/account#api in your keyring
formr_store_keys(host = "https://api.rforms.org",
  client_id = "YOUR_CLIENT_ID", client_secret = "YOUR_CLIENT_SECRET",
  account = "my-study")

# In each R session: authenticate with the stored credential
formr_api_authenticate(host = "https://api.rforms.org", account = "my-study")

# Inside a formr study (e.g. in an item's value or a feedback text),
# call it without arguments: formr supplies a short-lived token, if the
# study owner's account has API access.
formr_api_authenticate()
} # }
```
