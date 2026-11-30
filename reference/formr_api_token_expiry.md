# Get token expiry information

Returns information about when the current token expires.

## Usage

``` r
formr_api_token_expiry()
```

## Value

A list with:

- `expires_at`: POSIXct of expiry time (or NULL if unknown)

- `seconds_left`: Seconds until expiry (or NA if unknown)

- `is_expired`: TRUE if token has expired

## Examples

``` r
# Without a session, the token counts as expired
formr_api_token_expiry()$is_expired
#> [1] TRUE

if (FALSE) { # \dontrun{
# Not run: needs a live formr server and API credentials.
formr_api_authenticate(host = "https://api.rforms.org", account = "my-study")
formr_api_token_expiry()$seconds_left   # about 3600 for a fresh token
} # }
```
