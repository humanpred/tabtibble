# Changelog

## tabtibble 0.0.2.9002

- The `"typst"` backend shows the topic columns of a table
  (`topic_cols`) in three forms, chosen with the
  `tabtibble_topic_layout` attribute of the table:
  - every topic column a column at the left of the table, as LaTeX’s
    TopicLongTable does (`"column"`, the new default): a topic value is
    printed in the first row of its group and again in the first row of
    each page (or page column) the group continues onto, and nowhere
    else;
  - every topic column in a heading line above each group’s rows
    (`"header"`): one line at the left of the table with the topic
    values, outer to inner (“A, S001”, or “Part: A, Subject: S001” with
    `tabtibble_topic_labels`), which takes no column width and repeats
    at the top of each page the group continues onto. Before, each topic
    column had a line of its own, and the lines were right-aligned when
    the table’s first column was numeric;
  - the outermost topic columns in the heading line and the others as
    columns, for a table too wide to give every topic column a column:
    one value for each topic column, in their order or named by them,
    such as `c("header", "column")` or
    `c(Part = "header", Subject = "column")`. Under each new heading
    line the columns’ groups start again, and on a page the table
    continues onto both are repeated. Only the outermost topic columns
    can be in the heading line; any other choice is an error.

  A table that set `tabtibble_topic_labels` therefore now gets the
  column layout by default, and that attribute is read only for the
  heading line. A missing topic value is now a group of its own rather
  than an error.
- A topic value or a heading line repeated at the top of a page is
  followed by a continuation mark, “(continued)”: “S001 (continued)”,
  “Part: A, Subject: S001 (continued)”. The first one of a group has no
  mark, and a repeated heading line has it once, at its end. The
  `tabtibble_topic_continued` attribute of a table gives another mark,
  or `""` for none. The mark costs a table nothing: with it every row is
  as tall, and every page holds the same rows, as without it, and no
  table is refused because of it (the third point below has the one
  exception to the rows).
  - A repeat shows the mark only where that adds no line, which is where
    the mark fits on the last line of the repeated text. Elsewhere the
    repeat is the text alone. A topic value with nothing to show
    (missing or empty) has no line for a mark, and its repeat in a
    column is as empty as it is.
  - A table with room for its marks gives it to them: where the table is
    no wider than the page also with each topic column as wide as its
    widest marked value, and each heading line with the width of its
    marked text, the columns get those widths, on every page, and every
    repeat has its mark. A table that would have to narrow a column for
    that is laid out as it is without a mark, and so is a table that
    gives a column a share of its width (a `tabtibble_widths` value such
    as `"40%"` or `"2fr"`). The room is given to all of a table’s marks
    or to none.
  - Whether a table has that room is judged with the column header in
    its row, every heading line in the row of the first one, and every
    other cell in the first row under the column header. A rule of the
    document for the column header’s row
    (`#show table.cell.where(y: 0): strong`) is taken as it applies; a
    rule for a row further down by the row’s number is not. Where such a
    rule makes cells narrower than they would be in the first row, a
    table with room can go without asking for it, and its repeats have
    no mark. Where it makes them wider, a table can ask for room it has
    not: Typst then narrows its columns as it does those of any table
    wider than its place, and a cell can wrap that does not without the
    mark. Nothing is refused or runs out of the table.
  - Topic columns and the mark cost compile time, and a table without
    them is the measure. How much depends on the Typst version, the
    machine and the table: of a long listing, the table with its topic
    columns as columns has been measured at one and a half to three
    times the compile time of the same cells in a plain table, and with
    the default mark at two to three times (the lower figures under
    Typst 0.15.1, the higher under 0.14.2). The mark’s part is that a
    table that asks for room is measured once more in each of Typst’s
    layout passes. With every topic column in the heading line the table
    takes about as long as a plain table, and with the mark one and a
    half to two times as long. For example, a listing of 3,000 rows with
    two topic columns and five numeric columns compiled
    - under Typst 0.15.1 in 3.0 s as a plain table, in 4.7 s with its
      topic columns and no mark, and in 6.5 s with the default mark;
      with both topic columns in the heading line, in 2.6 s and in 4.9
      s;
    - under Typst 0.14.2, on another machine, in 2.6 s, 4.5 s and 6.0 s,
      and in 2.1 s and 4.3 s.

    A short table differs less. `tabtibble_topic_continued = ""` avoids
    the mark’s part.
- A topic value shown in a column is kept in one piece on one page and
  is not hyphenated. Where Typst has to narrow a topic column, its
  values wrap between words and the rows of a group are as tall as the
  group’s wrapped value. A table whose topic value is taller than a page
  has room for, or whose topic column is narrower than the longest word
  of its values, is refused with a Typst compile error, instead of being
  laid out wrongly. The error names the table (by its caption) and the
  column, and says what to do: more width, shorter values, or topic
  columns in the heading line.
- A table with topic columns shown as columns writes one element of
  metadata for each of its rows, which shows nothing (the label
  `<tabtibble-topic-row>`; the value says which table and which row),
  and finds the rows that start a page from where its own were laid out.
  A document’s own `query(metadata)` sees these elements. A table reads
  only those of its own rows, so a table in a page header, a table in a
  cell of another table, and a table printed twice each repeat their own
  values, whatever else in the document has that label.
- A heading line writes a value with nothing to show as “(missing)” when
  it is missing and “(blank)” when it is empty (“Part: A, Subject:
  (missing)”). Before, the place was left empty (“, c”), and a line of
  only such values made Typst warn about emphasis with no text in it.
- A heading line is never refused, which is its limit, as it was before
  these changes: Typst lays it out like any header row, so a word in it
  wider than the table runs over the table’s edge, and a line so tall
  that it leaves no room for a row under it on a page runs off the page.
- Text in a table, a column name, a topic value or a caption now renders
  as the characters it is made of. Before, Typst read more of it as
  markup than was escaped: a `//` started a comment and the rest of the
  cell was lost, a leading `-`, `+` or `=` became a bullet, a number or
  a heading, `~` a no-break space, `--` and `...` a dash and an
  ellipsis, and `'` and `"` typographic quotes. In the `"typst"` backend
  the `-` of a date, or of a text before a digit, was shown as a minus
  sign (U+2212); it is now the hyphen-minus the text has. A line end in
  a text is shown as a space, as a run of spaces is; a blank line in a
  column name or in a topic value of a heading line used to stop the
  compile (“unclosed delimiter”).
- In the `"typst"` backend a number prints a typographic minus. In a
  cell of a numeric column (integer or double: the columns that are
  right-aligned by default), the sign of the number and the sign of its
  exponent are the minus sign U+2212. tabtibble writes that character
  itself, so the rule is the same under every Typst version, and it goes
  by the column’s type, not by how a text reads: a column of text, a
  factor, a date or a date-time, a column name, a caption and the
  continuation mark show exactly the characters they have, and a
  hyphen-minus in them stays one (“-1.5” in a text, “2024-01-05”). A
  numeric topic column is a numeric column: its values have the minus
  sign in their column and in a heading line. A column named in
  `tabtibble_typst_raw` is written as given. The rule is the `"typst"`
  backend’s alone; the other backends hand their cells to knitr,
  tinytable, gt or flextable as before.

## tabtibble 0.0.2.9001

- The `"typst"` backend frames each table’s data with a rule under the
  column header (repeated with the header on every page) and one at the
  end of the table. Attributes on a table adjust it further:
  `tabtibble_header_cols` (the number of leading columns that label
  their rows, separated from the rest by a vertical rule),
  `tabtibble_widths` (Typst column widths, such as `"auto"`, `"3cm"`, or
  `"2fr"`), `tabtibble_topic_labels` (`TRUE` shows each topic header as
  “: ”), and `tabtibble_typst_raw` (columns whose cells are Typst
  markup, such as `$r^2$`, written without escaping).
- [`knit_print()`](https://rdrr.io/pkg/knitr/man/knit_print.html) now
  detects whether it is rendering under Quarto or plain R Markdown/knitr
  (`knitr::opts_knit$get("quarto.version")`, falling back to the
  `QUARTO_PROJECT_ROOT`/`QUARTO_DOCUMENT_PATH` environment variables).
  Under Quarto, behavior is unchanged: each table keeps its crossref div
  (the `"typst"` backend only makes sense there, and now falls back to
  the `"markdown"` backend outside Quarto). Under plain R Markdown, that
  div is skipped – rendered by plain Pandoc it would show up as literal,
  uncaptioned text – and each table instead gets an ordinary caption the
  output target understands:
  [`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html)’s own
  `caption` for the markdown backend (in its native format for the
  detected target –
  [`detect_output_target()`](https://humanpred.github.io/tabtibble/reference/detect_output_target.md)
  reports `"typst"`, `"latex"`, `"html"`, `"docx"`, or `"other"` –
  rather than always a Markdown pipe table), or
  `tinytable`/`gt`/`flextable`’s own captioning. This keeps older Rmd
  reports working. New `tabtibble.render_mode` and
  `tabtibble.output_target` options force the detected mode/target
  (mainly for tests, or when detection is wrong for some environment).
- [`knit_print()`](https://rdrr.io/pkg/knitr/man/knit_print.html) no
  longer requires `results='asis'` on the chunk header. By default
  (`tabtibble.knitr.auto.asis`, `TRUE`), the rendered markdown is
  returned as
  [`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html)
  – the same mechanism pander uses for its `knitr.auto.asis` option – so
  knitr inserts it directly whatever the chunk’s `results` setting. Set
  `options(tabtibble.knitr.auto.asis = FALSE)` to go back to writing
  directly with [`cat()`](https://rdrr.io/r/base/cat.html) (which does
  need `results='asis'`, and warns when it is missing).
- **Breaking:**
  [`print_tabtibble()`](https://humanpred.github.io/tabtibble/reference/print_tabtibble.md)’s
  S3 generic no longer declares a `caption` formal, so calling it
  directly needs none; the default method still accepts `caption` (now
  defaulting to `NULL`) for the R Markdown mode captioning above. A
  custom `print_fun` passed to
  [`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md)
  still receives the caption as before; if you wrote a `print_tabtibble`
  method expecting a required `caption` formal with no default, give it
  a default instead.
- [`new_tab_tibble()`](https://humanpred.github.io/tabtibble/reference/new_tab_tibble.md)
  gains an optional `label` column (a Quarto label, without the `tbl-`
  prefix). When absent, a stable label is derived from each table’s
  caption, so re-rendering a report reproduces the same labels.
- [`knit_print.tab_tibble()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_tibble.md)
  /
  [`knit_print.tab_list()`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md)
  now wrap each table in a fenced Div (`::: {#tbl-<label>} ... :::`) so
  `@tbl-<label>` resolves and, for a Quarto report rendered with the
  Typst PDF engine, the table appears in a Typst list of tables
  (`#outline(target: figure.where(kind: "quarto-float-tbl"))`).
- New `tabtibble.backend` option selects how a plain data.frame table is
  rendered: `"markdown"` (the default, via
  [`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html), no extra
  dependency), `"tinytable"`, `"gt"`, `"flextable"`, or `"typst"`. A
  table already built with one of those packages, or with `table1`, is
  printed via its own
  [`knit_print()`](https://rdrr.io/pkg/knitr/man/knit_print.html) method
  regardless of the option. A missing backend package raises a classed
  `tabtibble_missing_package` condition.
- New `"typst"` backend, and a `topic_cols` column on
  [`new_tab_tibble()`](https://humanpred.github.io/tabtibble/reference/new_tab_tibble.md),
  reproduce LaTeX’s TopicLongTable natively in Typst: a table sorted by
  one or more “topic” columns (for example subject, then analyte) prints
  each topic value once, as a group header above its rows, and the
  column header and current topic repeat at the top of each page the
  group continues onto (Typst’s own `table.header(level = ...)`,
  verified against the installed Typst 0.14.2).
  [`new_tab_tibble()`](https://humanpred.github.io/tabtibble/reference/new_tab_tibble.md)
  validates that `topic_cols` names real columns and that the table is
  already sorted by them. Column alignment defaults to right for numeric
  columns and left otherwise, overridable with a `tabtibble_align`
  attribute on the table. The other backends ignore `topic_cols`, so its
  columns just repeat their values on every row.
- [`new_tab_list()`](https://humanpred.github.io/tabtibble/reference/new_tab_tibble.md)
  now also accepts `gt`, `tinytable`, and `flextable` objects that were
  already built (previously only data.frame-like and `table1` objects).
- Caption and cell text containing Typst-significant characters
  (`* _ # @ $ < > \` \[ \]\` or a backslash) are now escaped so they
  render literally in a Typst report.
- [`print_tabtibble.default()`](https://humanpred.github.io/tabtibble/reference/print_tabtibble.md)
  no longer uses `pander`; `pander` has been dropped from Suggests.

## tabtibble 0.0.1

CRAN release: 2025-03-10

- Initial CRAN submission.
