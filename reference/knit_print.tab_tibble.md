# Print a tab_tibble

Print a tab_tibble

## Usage

``` r
# S3 method for class 'tab_tibble'
knit_print(
  x,
  ...,
  typst_page = attr(x, "tabtibble_page", exact = TRUE),
  typst_page_limit = attr(x, "tabtibble_page_limit", exact = TRUE)
)
```

## Arguments

- x:

  The `tab_tibble` object to print

- ...:

  Passed to subsequent methods

- typst_page, typst_page_limit:

  How the tables choose their page orientation, and the wrap limit of
  that choice: by default the `"tabtibble_page"` and
  `"tabtibble_page_limit"` attributes of `x`. See
  [`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md).

## Value

The result of `knit_print(x$table, ...)`: by default (see
[`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md))
a
[`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html)
value, so a chunk printing a `tab_tibble` needs no `results='asis'`.

## See also

Other knitters:
[`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md)
