# Resolve where a table shows each of its topic columns

Resolve where a table shows each of its topic columns

## Usage

``` r
resolve_typst_topic_layout(topic_layout = NULL, topic_cols = character(0))
```

## Arguments

- topic_layout:

  `NULL` (every topic column a column), or the
  `"tabtibble_topic_layout"` attribute: `"column"` or `"header"`, either
  a single value for all the topic columns or one value for each, named
  by topic column or in their order. The `"header"` columns must be the
  outermost ones; see
  [`render_typst_table()`](https://humanpred.github.io/tabtibble/reference/render_typst_table.md).

- topic_cols:

  The topic columns, outer to inner.

## Value

A character vector of `"column"` and `"header"`, one for each topic
column, the `"header"` values first.
