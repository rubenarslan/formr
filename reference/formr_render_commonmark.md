# Knit R Markdown text and render it to HTML with CommonMark

Runs the R code in `text` with
[`knitr::knit()`](https://rdrr.io/pkg/knitr/man/knit.html) and converts
the result to HTML with
[`commonmark::markdown_html()`](https://docs.ropensci.org/commonmark/reference/commonmark.html)
(hard line breaks, autolinks, strikethrough, tables and smart
punctuation) instead of pandoc.

## Usage

``` r
formr_render_commonmark(text)
```

## Arguments

- text:

  that will be passed to knitr

## Value

A length-1 character string of HTML rendered from CommonMark.

## Examples

``` r
formr_render_commonmark("There are only `r sample(2:3, 1)` types of people.")
#> [1] "<p>There are only 2 types of people.</p>\n"
```
