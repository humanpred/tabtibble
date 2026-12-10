# Render a data.frame as a raw Typst table, with optional repeating topic values

Emits a fenced `{=typst}` block (which Quarto passes through verbatim)
containing a `#table(...)` whose column header repeats
(`table.header(repeat: true, ...)`) on every page the table continues
onto. A rule (`table.hline()`) closes the column header, so it repeats
with it under the header on every page, and another ends the table: the
rules frame the data. Without `topic_cols`, this is an ordinary
repeating-header table.

## Usage

``` r
render_typst_table(x, topic_cols = character(0), caption = NULL, ...)
```

## Arguments

- x:

  A data.frame.

- topic_cols:

  Character vector of column names (outer to inner) whose values group
  the rows and repeat on each page, or `character(0)` (the default) for
  an ordinary table.

- caption:

  The table's caption, or `NULL`. It is not written with the table
  (Quarto's crossref wrapper has it); it names the table in the compile
  errors that refuse it.

- ...:

  Unused; present for interface consistency with the other backends.

## Value

`NULL`, invisibly; called for the side effect of writing the rendered
table with [`cat()`](https://rdrr.io/r/base/cat.html).

## Details

When `topic_cols` is non-empty, the values of those columns are printed
once for each group of rows that shares them, and again at the top of
each page the group continues onto; `x` must already be sorted by
`topic_cols`
([`new_tab_tibble()`](https://humanpred.github.io/tabtibble/reference/new_tab_tibble.md)
checks this). A topic column is shown in one of two places, and the
`"tabtibble_topic_layout"` attribute of `x` says which, for all the
topic columns at once or for each:

- `"column"` (the default) keeps the topic column as a column, at the
  left of the table and left-aligned, as LaTeX's TopicLongTable does. A
  value is printed in the first row of its group, and in the first row
  of each page (or page column) the group continues onto, and nowhere
  else. The repeated value is followed by the continuation mark ("S001
  (continued)") where the mark has room; see below. Where Typst has to
  narrow a topic column, its values wrap, between words (a topic value
  is not hyphenated), and each row of a group is as tall as the group's
  wrapped value. A topic value is kept in one piece on one page. The
  table is refused, with a Typst compile error that names the table (by
  its caption) and the column, when a topic value is taller than a page
  has room for, or when a topic column is narrower than the longest word
  of its values: give the table more width, shorten the values, or move
  topic columns to the heading line.

- `"header"` puts the topic column in the heading line: one line above
  the group's rows with the values of all the topic columns that are in
  it, outer to inner, separated by ", " and left-aligned, as a repeating
  header row (`table.header(level = 2, ...)`) spanning the table's
  columns. These topic columns take no width of their own. A value with
  nothing to show is written "(missing)" when it is missing and
  "(blank)" when it is empty, as an empty place in a line says nothing
  (in a column, an empty cell does). Repeated at the top of a page the
  group continues onto, the line ends with the continuation mark, once
  ("Part: A, Subject: S001 (continued)"), where the mark has room; see
  below. A heading line is never left alone at the bottom of a page –
  Typst keeps a `table.header` row with at least the row after it,
  verified against a render long enough to force the break. A heading
  line is never refused, and that is its limit: Typst lays it out like
  any header row, so a word in it wider than the table runs over the
  table's edge, and a line so tall that it leaves no room for a row
  under it on a page runs off the page.

The continuation mark is "(continued)". The
`"tabtibble_topic_continued"` attribute of `x` gives another, as a
single string, or `""` for no mark: a repeated value is then the value
alone. The mark costs a table nothing: with the mark every row is as
tall, and every page holds the same rows, as without it, and no table is
refused because of it. (The last point below has the one exception to
the rows, in a document with rules for rows by their number.)

- A repeat shows the mark only where that adds no line: where the text
  with the mark takes no more lines, in the width the text has, than the
  text alone. Elsewhere the repeat is the text alone. A topic value with
  nothing to show (missing or empty) has no line for a mark, and its
  repeat in a column is as empty as it is.

- A table with room for its marks gives it to them. Where the table is
  no wider than the place it is written in also when each topic column
  is as wide as its widest marked value, and each heading line has the
  width of its marked text, the columns get those widths, on every page,
  and every repeat has its mark. A table that would have to narrow a
  column for that is laid out as it is without a mark. So is a table
  that gives a column a share of its width (a `"tabtibble_widths"` value
  such as `"40%"` or `"2fr"`), in which a mark is shown where it happens
  to fit. The room is given to all of a table's marks or to none.

- Whether a table has that room is judged with the column header in its
  row, with every heading line in the row of the first one, and with
  every other cell in the first row under the column header. So a rule
  of the document for the column header's row
  (`#show table.cell.where(y: 0): strong`) is taken as it applies, and a
  rule for a row further down by the row's number (every other row, or
  the last one) is not. That is the limit of the judgment, and what it
  costs depends on what such a rule does to the width of a cell. Where
  the cells are narrower in their rows than they would be in the first
  one, a table with room can go without asking for it, and repeats are
  shown without their mark. Where they are wider, a table can ask for
  room it has not: Typst then narrows its columns as it does those of
  any table wider than its place, and a cell can wrap that does not
  without the mark. Nothing is refused or runs out of the table in
  either case; `"tabtibble_topic_continued"` of `""` keeps the layout
  from depending on it.

Topic columns and the mark cost compile time, and how much depends on
the Typst version, the machine and the table. Of a long listing, a table
with its topic columns as columns has been measured at one and a half to
three times the compile time of the same cells in a plain table, and
with the default mark at two to three times: about 1.6 and 2.2 times
under Typst 0.15.1, and from 1.7 and 2.1 to 2.8 and 3.1 times under
Typst 0.14.2. The mark's part is that a table that asks for room is
measured once more in each of the passes in which Typst lays a document
out. With every topic column in the heading line the table takes about
as long as a plain table, and with the mark one and a half to two times
as long, under either version. A short table differs less.
`"tabtibble_topic_continued"` of `""` avoids the mark's part.

The three forms this gives:

- every topic column a column: `"column"`, or no attribute;

- every topic column in the heading line: `"header"`. The table then
  needs at least one column that is not a topic column;

- the outermost topic columns in the heading line and the others as
  columns, for a table too wide to give every topic column a column: one
  value for each topic column, in their order or named by them, such as
  `c("header", "column")` or `c(Part = "header", Subject = "column")`.
  Only the outermost topic columns can be in the heading line (the
  `"header"` values come first); anything else is an error. Under each
  new heading line the columns' groups start again, and on a page the
  table continues onto both the heading line and the columns' values are
  repeated, each with the mark where it has room.

A table with topic columns shown as columns finds the rows that start a
page from where its rows were laid out. For that it writes one element
of metadata for each of its rows, which shows nothing: it has the label
`<tabtibble-topic-row>`, and as its value a dictionary of the `table` it
is of (the location the table is written at) and the number of its
`row`. So a document's own `query(metadata)` finds one such element for
each row of each of these tables among its own metadata. A table reads
only the elements of its own rows: a table in a page header, a table in
a cell of another, the same table printed twice, and other metadata with
that label do not change what it repeats.

Other attributes of `x` adjust the table. Those for columns are for the
data columns (the columns not in `topic_cols`):

- `"tabtibble_align"`: the column alignment; see
  [`resolve_typst_align()`](https://humanpred.github.io/tabtibble/reference/resolve_typst_align.md).

- `"tabtibble_widths"`: the column widths; see
  [`resolve_typst_widths()`](https://humanpred.github.io/tabtibble/reference/resolve_typst_widths.md).

- `"tabtibble_header_cols"`: the number of leading data columns that
  label their rows; a vertical rule (`table.vline()`) separates them
  from the other columns.

- `"tabtibble_topic_labels"`: `TRUE` for the heading line to show each
  topic value as ": " instead of the value alone, so the line says what
  it is ("Part: A, Subject: S001" rather than "A, S001"). A topic column
  shown as a column is named in the column header and does not read it.

- `"tabtibble_typst_raw"`: the names of data columns whose cells are
  already Typst markup (for example `$r^2$`); they are written as given,
  not escaped, so the caller escapes any literal text in them. The other
  backends do not read these attributes, so under them (and under the
  markdown fallback outside Quarto) a raw column is escaped like any
  other and its markup shows literally.

Cell text is escaped (see
[`escape_typst()`](https://humanpred.github.io/tabtibble/reference/escape_typst.md)),
so a cell shows the characters of its text, and column names, in the
column header and in the heading line, are escaped like cell text. A
number is the exception: in a cell of a numeric column
([`is.numeric()`](https://rdrr.io/r/base/numeric.html), the columns that
are right-aligned by default), the `-` of the number's sign and of its
exponent is written as the minus sign, U+2212. That goes by the column's
type, not by how a text reads: the `-` of a column of text, of a factor,
of a date or a date-time, of a column name and of the continuation mark
stays a hyphen-minus. A numeric topic column is a numeric column, and
its values have the minus sign in their column and in the heading line.
