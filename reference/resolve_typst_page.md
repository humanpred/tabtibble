# Resolve how a printed tab_tibble chooses its page orientation

Resolve how a printed tab_tibble chooses its page orientation

## Usage

``` r
resolve_typst_page(page = NULL)
```

## Arguments

- page:

  `NULL` (`"none"`), or the `"tabtibble_page"` attribute of a
  `tab_tibble` (or the `typst_page` argument of
  [`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md)):
  `"none"`, `"auto"`, `"portrait"` or `"landscape"`. See
  [`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md).

## Value

A single string.
