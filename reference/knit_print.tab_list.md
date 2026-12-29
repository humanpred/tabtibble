# Print a tab_list

Print a tab_list

## Usage

``` r
# S3 method for class 'tab_list'
knit_print(
  x,
  ...,
  caption,
  label = NULL,
  topic_cols = NULL,
  print_fun = NULL,
  tab_prefix = NULL,
  tab_suffix = "\n\n",
  typst_page = NULL,
  typst_page_limit = NULL,
  typst_top_level = TRUE
)
```

## Arguments

- x:

  The `tab_list` object to print

- ...:

  passed to `print_fun`

- caption:

  The caption for each table as a character vector

- label:

  Character vector of Quarto labels (without the `tbl-` prefix), one per
  table, matching `x` in length. `NULL` (the default) derives a label
  from each caption via
  [`derive_label()`](https://humanpred.github.io/tabtibble/reference/derive_label.md).

- topic_cols:

  A list the same length as `x`, each element a character vector of
  column names whose values group the rows and repeat on each page (used
  only by the `"typst"` backend; see the section on its tables); `NULL`
  (the default) is treated as an empty vector for every table. Before a
  table using the `"typst"` backend, Typst rules are emitted ahead of
  the table's own crossref div that let its figure break across pages
  and keep its caption on the page of its first rows, never alone at the
  foot of a page – see
  [`topictable::typst_figure_rules()`](https://humanpred.github.io/topictable/reference/typst_figure_rules.html).

- print_fun:

  Override the default printing using `print_tabtibble`. If provided it
  is a function taking arguments of `x` (one data.frame to print),
  `caption` (the caption for that data.frame), and `...`.

- tab_prefix, tab_suffix:

  Any text to add before/after each figure (`NULL` to omit), with a
  blank line before and after the text. `tab_suffix` can also be one
  string for each table, such as each table's footnotes; with
  `typst_page` it is inside the wrapper, on the pages of the tables.

- typst_page:

  How the tables choose the orientation of their pages, once for all of
  them: `"none"` (the default, `NULL` too), `"auto"`, `"portrait"` or
  `"landscape"`. Used only under Quarto with the `"typst"` backend; with
  any other backend it does nothing. Other than `"none"`, the tables
  must be printed at the top level of the document, not inside any
  container, or a table that turns the page stops the document (see the
  section on page orientation, and `typst_top_level`).

- typst_page_limit:

  The wrap limit of `"auto"`: a single positive number, or `NULL` (the
  default) for the ratio of the heights of the text on the page as it is
  and on the page flipped. It applies only to tables that together are
  taller than one page (see the section on page orientation); to turn a
  shorter table, ask for `"landscape"`.

- typst_top_level:

  `TRUE` (the default) when the tables are printed at the top level of
  the document; `FALSE` makes `typst_page` `"none"`, with a message,
  where a caller cannot promise that.

## Value

With `tabtibble.knitr.auto.asis` `TRUE` (the default), a
[`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html)
character value holding the rendered markdown. With it `FALSE`, `x`
invisibly (the markdown is written with
[`cat()`](https://rdrr.io/r/base/cat.html) as a side effect instead).

## Details

Individual tables are printed with the
[`print_tabtibble()`](https://humanpred.github.io/tabtibble/reference/print_tabtibble.md)
S3 generic function. Under Quarto (see
[`detect_render_mode()`](https://humanpred.github.io/tabtibble/reference/detect_render_mode.md)),
each table is wrapped in a fenced Div with id `#tbl-<label>` (Quarto's
syntax for a crossreferenceable table from computational output), so
`@tbl-<label>` resolves and, when the report target is Typst, the table
appears in a Typst
`#outline(target: figure.where(kind: "quarto-float-tbl"))` (the list of
tables; that outline call belongs in the report template, not here). The
caption is emitted once, as the Div's trailing paragraph, which Quarto
promotes to the figure's caption; it is Typst/Pandoc-escaped (see
[`topictable::typst_escape()`](https://humanpred.github.io/topictable/reference/typst_escape.html))
so caption text containing markup-significant characters renders
literally.

Under plain R Markdown, that Div is skipped: rendered by plain Pandoc
(no Quarto filter to interpret it), it would show up as a literal,
uncaptioned wrapper rather than a table figure. Instead, each table
carries an ordinary caption the output target understands – see
[`render_backend_table()`](https://humanpred.github.io/tabtibble/reference/render_backend_table.md)
– so a report that never used Quarto keeps working exactly as it did
before crossref support was added.

By default (the `tabtibble.knitr.auto.asis` option, `TRUE`), the
rendered markdown is captured and returned as
[`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html),
the same mechanism pander uses for its `knitr.auto.asis` option: knitr
inserts an asis-classed return value into the document directly,
whatever the chunk's own `results` setting, so a chunk printing a
`tab_tibble`/`tab_list` needs no `results='asis'` chunk option. Set
`options(tabtibble.knitr.auto.asis = FALSE)` to opt out and go back to
writing directly with [`cat()`](https://rdrr.io/r/base/cat.html)
(requiring `results='asis'`, with a warning when it is missing) – useful
if something downstream needs to see the literal
[`cat()`](https://rdrr.io/r/base/cat.html) side effect rather than a
returned value.

## Tables of the `"typst"` backend

The `"typst"` backend writes tables with
[`topictable::topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.html),
under Quarto. The help of that function says how the tables are laid out
and what its arguments take. In a document rendered to PDF by LaTeX, to
HTML or to Markdown, the tables are written as LaTeX or HTML. topictable
has no output for other formats, such as Word, and stops there with an
error, which names the arguments below rather than the attributes, as
its other errors do.

These attributes of a table give the arguments:

|  |  |
|----|----|
| Attribute of the table | Argument of [`topictable::topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.html) |
| `"tabtibble_align"` | `align` (values for topic columns are not used) |
| `"tabtibble_widths"` | `widths` |
| `"tabtibble_header_cols"` | `header_cols` |
| `"tabtibble_typst_raw"` | `raw_cols` |
| `"tabtibble_topic_layout"` | `topic_layout` |
| `"tabtibble_topic_labels"` | `topic_labels` |
| `"tabtibble_topic_continued"` | `topic_continued` (`NA` for no mark) |

Everything else, such as rules, fonts and fills, follows the
`topictable.options` option; see
[`topictable::topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.html).
The other backends do not read the attributes, so under them a raw
column is escaped like any other.

## Page orientation (Typst)

Under Quarto with the `"typst"` backend, a printed `tab_list` (and a
`tab_tibble`, through its `"tabtibble_page"` attribute) can choose the
orientation of the pages its tables are on. It chooses once for all of
them, so that tables with the same columns look alike, when Typst
compiles the document.
[`topictable::topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.html)
has the rules in full.

- `"none"` (the default): the tables are on the pages of the document.

- `"auto"`: the tables stay on the document's page where they fit it,
  and go to the page turned where they do not, or where they would be
  much taller than there (see `typst_page_limit`). Where they fit
  neither with a `"tabtibble_topic_layout"` of `"auto"`, topic columns
  move to the heading line.

- `"portrait"` or `"landscape"`: the tables are on a page of that
  orientation.

The tables, with their captions and the text of `tab_suffix` (such as
footnotes), are written inside one wrapper, and a turned page starts and
ends with it.

**The caller's guarantee.** With `typst_page` other than `"none"`, the
tables must be printed at the top level of the document: not inside a
Quarto div (a callout, a layout of columns), a list, or a Typst block,
box, grid or page header. Typst refuses to change the page inside any of
these, with the compile error "page configuration is not allowed inside
of containers", which stops the document. The error comes only with a
table that turns the page. A caller that cannot promise the top level
gives `typst_top_level = FALSE`: the tables are then printed as with
`"none"`, with a message of class
`tabtibble_message_typst_page_not_top_level`.

## See also

Other knitters:
[`knit_print.tab_tibble()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_tibble.md)
