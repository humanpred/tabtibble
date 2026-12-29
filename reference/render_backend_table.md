# Render a plain data.frame table body through the selected backend

An S3 generic with one method for each backend. A new backend is a new
method, for the class `tabtibble_backend_<name>`.

## Usage

``` r
render_backend_table(
  backend,
  x,
  topic_cols = character(0),
  caption = NULL,
  ...
)

# Default S3 method
render_backend_table(
  backend,
  x,
  topic_cols = character(0),
  caption = NULL,
  ...
)

# S3 method for class 'tabtibble_backend_markdown'
render_backend_table(
  backend,
  x,
  topic_cols = character(0),
  caption = NULL,
  ...
)

# S3 method for class 'tabtibble_backend_tinytable'
render_backend_table(
  backend,
  x,
  topic_cols = character(0),
  caption = NULL,
  ...
)

# S3 method for class 'tabtibble_backend_gt'
render_backend_table(
  backend,
  x,
  topic_cols = character(0),
  caption = NULL,
  ...
)

# S3 method for class 'tabtibble_backend_flextable'
render_backend_table(
  backend,
  x,
  topic_cols = character(0),
  caption = NULL,
  ...
)

# S3 method for class 'tabtibble_backend_typst'
render_backend_table(
  backend,
  x,
  topic_cols = character(0),
  caption = NULL,
  ...
)
```

## Arguments

- backend:

  The backend, from `tabtibble_backend()`, which gives the one that the
  `tabtibble.backend` option names.

- x:

  A data.frame.

- topic_cols:

  Character vector of column names whose values group the rows and
  repeat on each page (see
  [`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md));
  only used by the `"typst"` backend under Quarto. The other backends –
  and `"typst"` itself outside Quarto, see below – ignore it gracefully:
  the named columns stay as ordinary columns, so their values repeat on
  every row, as if `topic_cols` had not been set.

- caption:

  The table's caption, or `NULL`. Ignored under Quarto (the crossref
  wrapper in
  [`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md)
  applies it instead); under R Markdown, applied via the backend's own
  captioning (see above).

- ...:

  Passed to the backend's table constructor
  ([`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) /
  [`tinytable::tt()`](https://vincentarelbundock.github.io/tinytable/man/tt.html)
  / [`gt::gt()`](https://gt.rstudio.com/reference/gt.html) /
  [`flextable::flextable()`](https://davidgohel.github.io/flextable/reference/flextable.html));
  unused by `"typst"` under Quarto.

## Value

`NULL`, invisibly; called for the side effect of writing the rendered
table with [`cat()`](https://rdrr.io/r/base/cat.html).

## Methods (by class)

- `render_backend_table(default)`: The error for an option that is not
  the name of a backend.

- `render_backend_table(tabtibble_backend_markdown)`: A table by
  [`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html).

- `render_backend_table(tabtibble_backend_tinytable)`: A table by
  [`tinytable::tt()`](https://vincentarelbundock.github.io/tinytable/man/tt.html).

- `render_backend_table(tabtibble_backend_gt)`: A table by
  [`gt::gt()`](https://gt.rstudio.com/reference/gt.html).

- `render_backend_table(tabtibble_backend_flextable)`: A table by
  [`flextable::flextable()`](https://davidgohel.github.io/flextable/reference/flextable.html).

- `render_backend_table(tabtibble_backend_typst)`: A table by
  [`topictable::topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.html),
  under Quarto. Its caption comes from Quarto's crossref Div, so outside
  Quarto the table is that of the `"markdown"` backend, which writes the
  caption itself.
