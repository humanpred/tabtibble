# Changelog

## tabtibble 0.0.2.9007

- A missing (`NA`) caption is an error that says which table has it. It
  was printed as “NA”, or stopped with an error about something else.
  `""` is a table without a caption; where several have none, give each
  a `label`.
- The label of a caption that starts with the word “Tbl” does not start
  with `tbl-`, so that
  [`new_tab_tibble()`](https://humanpred.github.io/tabtibble/reference/new_tab_tibble.md)
  accepts its own result. References to such a table by its derived
  label have to be changed.
- The text of `tab_prefix` and `tab_suffix` has a blank line before and
  after it. Without line ends of its own, it ran into the markup of the
  table next to it.
- A `tabtibble.backend` option that is not the name of a backend is an
  error for every data.frame that is printed. A number could leave out
  the tables without notice.
- The `"tinytable"` backend shows characters such as `_` and `*` as they
  are in HTML, LaTeX and Word documents, without a backslash. Column
  names are escaped there, too.

## tabtibble 0.0.2.9006

- The `"typst"` backend writes its tables with the new package
  topictable, which has the table writer, the page orientation and the
  escaping of Typst text that were in tabtibble. The `"tabtibble_*"`
  attributes of a table are as before, except for these:
  - `"tabtibble_topic_continued"` of `NA` gives no continuation mark.
    `""` is an error.
  - `"tabtibble_align"` that names a column the table has not is an
    error, and it no longer has to name every column.
  - The attributes that name columns or give text are character vectors,
    not factors.
- The `"typst"` backend refuses a table without columns, one with two
  columns of the same name, and one with a column that holds several (a
  matrix).
- Tables of the `"typst"` backend have the look of topictable: a topic
  value is one cell that spans the rows of its group, a group that fits
  on a page is kept on one page, and a rule is above the column header.
  The `topictable.options` option changes these and the rules, fonts and
  fills of the tables.
- Under Quarto, the `"typst"` backend also writes its tables in
  documents rendered to HTML, to Markdown, and to PDF by LaTeX. They
  were missing there without notice. In other formats, such as Word, it
  is now an error.
- The rows of a table with `topic_cols` no longer have to be sorted by
  them. The rows of each group have to be together.
- What a printed `gt`, `tinytable`, `flextable` or topictable table
  needs from its document, such as LaTeX packages, is now given to
  knitr.
- `^` in the text of a caption or cell shows as it is, rather than as
  the start of a superscript, and a caption can start with `:`.
- In Typst, the metadata that say what a table or a page wrapper decided
  are named `<topictable-topic-form>` and `<topictable-page>`.

## tabtibble 0.0.2.9005

- A table printed with the `"typst"` backend under Quarto keeps its
  caption on the page of its first rows: a caption that would be left
  alone at the foot of a page goes to the next page with the table,
  inside a page wrapper (`"tabtibble_page"`) and outside one, on
  portrait and landscape pages. A table longer than a page still breaks,
  its caption once, on its first page. The rule is written with the rule
  that lets the table’s figure break, before each table
  (`emit_typst_figure_rules()`), and changes nothing where no caption
  would be left alone: the page decisions and the continuation marks are
  as before.

## tabtibble 0.0.2.9004

- A printed `tab_tibble` (through its `"tabtibble_page"` attribute) or
  `tab_list` (the `typst_page` argument of
  [`knit_print()`](https://rdrr.io/pkg/knitr/man/knit_print.html)) can
  choose the orientation of the pages its tables are on, under Quarto
  with the `"typst"` backend: `"auto"`, `"portrait"` or `"landscape"`;
  `"none"`, the default, prints as before. It is decided once for all
  the tables of the printed `tab_tibble`, when the document is compiled,
  from the page’s settings and from measuring the tables. With `"auto"`
  the tables are on the first of: the document’s own page, every topic
  column a column, where nothing is too narrow and the tables are no
  more than `"tabtibble_page_limit"` times as tall as on the page turned
  (by default the ratio of the two pages’ text heights: no more pages
  than turned); the page turned, every topic column a column; the
  document’s page with the fewest topic columns in the heading line; the
  page turned with them; and as a last resort the page turned with every
  topic column in the heading line and nothing refused, what is too wide
  running over. A document whose page is already landscape is never
  turned. `"portrait"` and `"landscape"` give the orientation, and the
  form is still found by measuring. Each wrapper records what it decided
  in one element of metadata (`<tabtibble-page>`).
  - The tables must be printed at the top level of the document. Inside
    a Quarto div, a list or a Typst container, a table that turns the
    page is Typst’s compile error “page configuration is not allowed
    inside of containers”. `knit_print(typst_top_level = FALSE)` prints
    the tables without turning any page, with a message of class
    `tabtibble_message_typst_page_not_top_level`.
  - `tab_suffix` can be one string for each table, so that each table’s
    footnotes are inside the wrapper, on its pages.
  - Limits: a table too wide for any page overruns at the last resort;
    turning the page starts the tables on a new page and ends them on
    their own, so the page before can end early; the turned pages carry
    the document’s header, footer and page numbers across their long
    side, and are landscape pages in the PDF; a word in a cell is taken
    whole, also where the document hyphenates, so a table can be turned
    that Typst could have kept by hyphenating.
  - Tables that together, with their captions and `tab_suffix` text, are
    no taller than one page of the document’s own orientation are never
    turned for wrapping: the wrap limit applies only to tables longer
    than a page, an explicit `tabtibble_page_limit` included (ask for
    `"landscape"` to turn a short table). A table that does not fit the
    page’s width is still turned. The record says when this rule kept
    the tables (`one-page`).
  - A page of automatic width or height is never turned; on it the steps
    that can still be decided are taken on the document’s page.
  - The heights and widths decided from are the table’s own, measured as
    Typst lays it out (the column header in its row, so the document’s
    rules for that row count); a rule for a body row by its number is
    not taken into account. A raw `table.cell` that only styles itself
    is read as its body; one that sets an inset is read as its body as a
    lower bound, so its table is decided from what can be read of it;
    one that spans rows or columns is not read, and its table is taken
    to fit where no topic column of it is a column. The record says
    `none` (not checked) for whether such a table overruns.
  - Deciding costs compile time only where a table is narrowed; see
    [`?knit_print.tab_list`](https://humanpred.github.io/tabtibble/reference/knit_print.tab_list.md)
    for times under Typst 0.14.2 and 0.15.1.

## tabtibble 0.0.2.9003

- New `"auto"` value of `tabtibble_topic_layout`, for all the topic
  columns of a table at once: the table takes the first form it can be
  laid out in, found when it is compiled. Every topic column is a column
  where the table can be laid out that way (as with `"column"`, which
  stays the default); otherwise the outermost topic column is in the
  heading line, then the next one too, until the table can be laid out
  or every topic column is in the line. An `"auto"` table is therefore
  never refused for a topic column: not for one narrower than a word of
  its values, and not for a value taller than the page. Whether a table
  would be refused depends on the widths Typst gives its columns, which
  no count of characters can tell, so Typst is asked: a probe with the
  table’s columns is measured in the width the table has. The table is
  the one the layout of the form it took gives, with the same mark,
  labels and widths, and each table of a document finds its own form.
  - Where a form has heading lines, it is tried with its tallest line
    and its tallest value together, whichever groups they belong to. So
    a table can have one topic column more in the heading line than it
    strictly needed, and never one fewer.
  - A table whose every column is a topic column keeps the innermost one
    a column, and can still be refused for it. A table with a raw column
    (`tabtibble_typst_raw`) whose cells are `table.cell`s of their own
    cannot be read cell by cell, and puts every topic column in the
    heading line.
  - The heading line’s own limit is as it was: a heading line is never
    refused, so a word in it wider than the table runs over the table’s
    edge, and a line so tall that it leaves no room for a row under it
    on a page runs off the page.
  - `"auto"` for some topic columns with `"column"` or `"header"` for
    others is an error.
  - Finding the form costs compile time: a long listing takes about a
    fifth longer with `"auto"` than with the layout it ends in, and
    about a third longer where two forms had to be tried first, under
    Typst 0.14.2 and under 0.15.1. For example, a listing of 3,000 rows
    with two topic columns and five numeric columns compiled
    - under Typst 0.15.1 in 6.4 s with `"column"` and in 7.6 s with
      `"auto"`; one with twelve numeric columns and subjects of one long
      word, which ends with both topic columns in the heading line, in
      9.9 s with `"header"` and in 12.7 s with `"auto"`;
    - under Typst 0.14.2, on another machine, in 5.7 s and 6.4 s, and in
      8.4 s and 10.8 s.
- Every table with topic columns now says which form it has, in one
  element of metadata, which shows nothing and which a program can ask
  for (`query(<tabtibble-topic-form>)` in Typst, `typst query` from
  outside): the table’s caption, the layout asked for, and the names of
  the topic columns in the heading line and of those shown as columns.
  The table’s label is not in it: the table is not given its label,
  which Quarto writes with the figure around the table.
- The Typst source of a table with topic columns is written differently,
  with the same output: the table’s data once (each topic column’s
  distinct values, and the rows), and one function that builds the table
  in a form, in place of the table written row by row in the form asked
  for. Code that pins the source needs updating. How long the source is
  depends on the layout. Of a listing of 3,000 rows, the source is about
  a third shorter with every topic column as a column (432,257 to
  275,024 bytes), about a sixth shorter with the outer topic columns in
  the heading line and the others as columns, and about an eighth longer
  with every topic column in the heading line (237,374 to 266,451
  bytes).
- A heading line repeated at the top of a page has its continuation mark
  where its own table’s group continues, also with a table with heading
  lines in the page header or footer. Before, all tables shared the one
  record of the line laid out last, so such a table, laid out again on
  every page, could take the mark from a repeat of the table under it or
  give it one that was not its own. Each table now keeps its own entry,
  named as its rows’ markers are, and removes it after its last row, so
  the record holds only the tables being laid out (one entry for a table
  in the page header, however many pages it is on).
- A table with topic columns no longer measures its values’ words in the
  column header’s style. The check that refuses a topic column narrower
  than the longest word of its values measured those words inside the
  column’s header cell, where a rule of the document for the header’s
  row applies, while the values show in the body. Under a rule that
  widens the header row’s text (`#show table.cell.where(y: 0): strong`,
  bold, a larger size) an `"auto"` table could be refused (its probe
  measured the words as the body shows them and took a form the check
  then refused), and a `"column"` table could be refused although its
  values fit their column. The words are now measured as the body shows
  them, by one definition (`tabtibble-topic-word-width`) that the check
  and the `"auto"` probe both use, and the check is in the column’s cell
  of the table’s first row. The limit: a rule for a body row by its
  number is not taken into account beyond the first under the column
  header (row 1, or row 2 under a heading line), whose style the words
  are measured in. A rule that makes that row’s text wider can refuse a
  table whose values fit, or stop an `"auto"` table (before, a
  `"column"` table compiled under such a rule); style rows by something
  other than their number, or put the topic column in the heading line.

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
