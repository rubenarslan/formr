# Apply Type Definitions and Labels

Turns the `created`, `modified` and `ended` columns (where present) into
date-times, gives choice items their value labels
([`haven::labelled()`](https://haven.tidyverse.org/reference/labelled.html))
and every item its label, and converts `number`, `range`, `date` and
`datetime` items.

## Usage

``` r
formr_api_recognise(item_list, results)
```

## Arguments

- item_list:

  A data frame containing item metadata.

- results:

  A data frame containing the raw results.

## Value

The results data.frame with item types applied: POSIXct timestamps and
choice items as
[`haven::labelled`](https://haven.tidyverse.org/reference/labelled.html)
vectors.

## Examples

``` r
agree <- list(`1` = "Strongly disagree", `2` = "Disagree", `3` = "Neutral",
  `4` = "Agree", `5` = "Strongly agree")
item_list <- data.frame(name = c("extra_1", "extra_2R", "extra_3"),
  type = "rating_button",
  label = c("I am talkative.", "I am reserved.", "I like parties."))
item_list$choices <- list(agree, agree, agree)
results <- data.frame(session = c("a", "b", "c"),
  extra_1 = c(5, 2, 4), extra_2R = c(1, 4, 2), extra_3 = c(4, 1, 5))

results <- formr_api_recognise(item_list, results)
results$extra_1
#> <labelled<double>[3]>: I am talkative.
#> [1] 5 2 4
#> 
#> Labels:
#>  value             label
#>      1 Strongly disagree
#>      2          Disagree
#>      3           Neutral
#>      4             Agree
#>      5    Strongly agree
```
