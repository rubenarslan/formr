# HTML output format in which every line break is kept

Custom rmarkdown template based on the standard
[`rmarkdown::html_document()`](https://pkgs.rstudio.com/rmarkdown/reference/html_document.html),
but with hard line breaks. Will add the pandoc '+hard_line_breaks'
argument if the origin format is markdown. Uses the extensions of
[`markdown_custom_options()`](https://rubenarslan.github.io/formr/reference/markdown_custom_options.md);
formr renders participant-facing R Markdown with it.

## Usage

``` r
markdown_hard_line_breaks(...)
```

## Arguments

- ...:

  all other arguments passed to
  [`rmarkdown::html_document()`](https://pkgs.rstudio.com/rmarkdown/reference/html_document.html)

## Value

An rmarkdown `output_format` object with hard line breaks enabled.
