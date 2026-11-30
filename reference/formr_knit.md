# Knit R Markdown text to Markdown

Runs the R chunks and inline R code in `text` with
[`knitr::knit()`](https://rdrr.io/pkg/knitr/man/knit.html) and returns
the resulting Markdown, without converting it to HTML.

## Usage

``` r
formr_knit(text)
```

## Arguments

- text:

  rmarkdown that will be knit

## Value

A length-1 character string of knitted markdown.
