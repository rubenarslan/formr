# Reverse Items and Update Labels

Reverses numeric items ending in 'R' based on metadata bounds.
Critically, it also updates
[`haven::labelled`](https://haven.tidyverse.org/reference/labelled.html)
attributes so that the text labels point to the new, reversed values.

## Usage

``` r
formr_api_reverse(results, item_list)
```

## Arguments

- results:

  A data frame containing the results.

- item_list:

  A data frame containing item metadata.

## Value

The results data.frame with reverse-keyed items (those ending in `R`)
flipped and their value labels remapped.

## Examples

``` r
agree <- list(`1` = "Strongly disagree", `2` = "Disagree", `3` = "Neutral",
  `4` = "Agree", `5` = "Strongly agree")
item_list <- data.frame(name = c("extra_1", "extra_2R", "extra_3"),
  type = "rating_button")
item_list$choices <- list(agree, agree, agree)
results <- data.frame(session = c("a", "b", "c"),
  extra_1 = c(5, 2, 4), extra_2R = c(1, 4, 2), extra_3 = c(4, 1, 5))

# extra_2R runs from 1 to 5, so each answer x becomes 6 - x
formr_api_reverse(results, item_list)$extra_2R
#> [1] 5 2 4
#> attr(,"reversed")
#> [1] TRUE
```
