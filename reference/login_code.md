# Gives the participant's login code, or its last characters

Use the last characters of the code, say 10, to connect a participant's
data with those of somebody else, such as a peer who rates them in
another study. The peer gets that part of the code in their link, and
their study stores it; you then merge by it. Ten characters are enough
to tell participants apart, but don't let the peer log in as the
participant: the whole code does, so don't give it to anybody but the
participant.

## Usage

``` r
login_code(substring_length = Inf)
```

## Arguments

- substring_length:

  how many characters to give, counted from the end of the code.
  Defaults to `Inf`, the whole code.

## Value

A length-1 character string. Outside a formr study there is no login
code, and the function stops with an error.

## Details

The part is taken from the end because the codes of test sessions and of
the participants you added with *New Named User* start with a name.

formr passes the login code only to code that contains
`.formr$login_code`. If `login_code()` stops with "No login code
available" inside your study, add that in a comment:
`login_code(10) # .formr$login_code`.

## Examples

``` r
if (FALSE) { # \dontrun{
# Not run: works only inside a formr study, e.g. in an email's text.
# A link for a peer, whose study stores what comes after ?target=
paste0("https://peers.example.org/?target=", login_code(10)) # .formr$login_code
} # }

# In your data, the same part of each participant's code
session <- c("ZmFrZS1leGFtcGxlLWNvZGUtMQ", "QW5vdGhlci1mYWtlLWNvZGUtMg")
substr(session, nchar(session) - 9, nchar(session))
#> [1] "LWNvZGUtMQ" "LWNvZGUtMg"
```
