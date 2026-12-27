# Create a new `tab_tibble` object

Create a new `tab_tibble` object

## Usage

``` r
new_tab_tibble(x)

new_tab_list(x)
```

## Arguments

- x:

  The object to convert. A data.frame (or tibble) with columns `table`
  (list of tables; see `new_tab_list()`), `caption` (character), and
  optionally `label` (character, unique, a valid Quarto label without
  the `tbl-` prefix – see
  [`derive_label()`](https://humanpred.github.io/tabtibble/reference/derive_label.md))
  and `topic_cols` (list column, one character vector per table, naming
  columns – in outer-to-inner order – whose values the `"typst"` backend
  prints once for each group of rows, and again on each page the group
  continues onto, instead of repeating them on every row; see
  [`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md)).
  When `label` is absent or `NA`/empty for a row, a stable label is
  derived from that row's caption, so re-rendering the same caption
  always yields the same label. Each `topic_cols[[i]]` must name columns
  present in `table[[i]]`, and the rows of each group must already be
  together in `table[[i]]`.

## Value

An object with the desired class

## Functions

- `new_tab_list()`: Create a new `tab_list` object
