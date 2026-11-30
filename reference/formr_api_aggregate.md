# Aggregate Scales

Computes a scale for each group of numeric items that share a stem
(`extra_1`, `extra_2R`, `extra_3` make the scale `extra`), unless a
column of that name exists already. Reverse-keyed items should be
reversed first
([`formr_api_reverse()`](https://rubenarslan.github.io/formr/reference/formr_api_reverse.md)).

## Usage

``` r
formr_api_aggregate(results, item_list, min_items = 2)
```

## Arguments

- results:

  A data frame/tibble containing the run results.

- item_list:

  A data frame containing item metadata (names, types, choices).

- min_items:

  Minimum number of numeric items a stem needs for a scale to be
  computed (default 2). Each row's mean uses all of the scale's items,
  so a missing answer gives a missing scale value.

## Value

The results data.frame with one added numeric column per scale (the row
mean of its items); scale reliability stored in attributes.

## Examples

``` r
agree <- list(`1` = "Strongly disagree", `2` = "Disagree", `3` = "Neutral",
  `4` = "Agree", `5` = "Strongly agree")
item_list <- data.frame(name = c("extra_1", "extra_2R", "extra_3"),
  type = "rating_button")
item_list$choices <- list(agree, agree, agree)
results <- data.frame(session = c("a", "b", "c"),
  extra_1 = c(5, 2, 4), extra_2R = c(1, 4, 2), extra_3 = c(4, 1, 5))

scored <- formr_api_aggregate(formr_api_reverse(results, item_list), item_list)
scored$extra
#> [1] 4.666667 1.666667 4.333333
#> attr(,"scale_items")
#> [1] "extra_1"  "extra_2R" "extra_3" 
#> attr(,"reliability_alpha")
#> [1] 0.9452055
#> attr(,"label")
#> [1] "extra Scale (Mean)"
attr(scored$extra, "reliability_alpha")
#> [1] 0.9452055
```
