# Render R Markdown text and return the output as a string

Writes `text` to a temporary `.Rmd` file, renders it with
[`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html)
and returns the contents of the rendered file. Without an
`output_format` (here or in the text's YAML header) that is a complete
HTML document.

## Usage

``` r
render_text(text, ...)
```

## Arguments

- text:

  that will be written to a tmp file and used as the input argument

- ...:

  all other arguments passed to
  [`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html)

## Value

A length-1 character string with the contents of the rendered file (by
default HTML).
