# The "typst" backend: a hand-written raw Typst `#table(...)` (no new
# dependency). A `topic_cols` group's values are printed once for the group
# and again at the top of each page the group continues onto, each topic
# column in one of two places, both verified against Typst 0.14.2 and
# 0.15.1:
#
# * "column" reproduces LaTeX's TopicLongTable: the topic column stays a
#   column at the left of the table, and its value is printed in the group's
#   first row and in the first row of each page (or page column) the group
#   continues onto. Typst has no table element that does this, so the table
#   finds the rows that start a page, from where its rows were laid out, and
#   tells its cells (see `.typst_topic_column_defs()`).
# * "header" writes the value in the heading line above the group's rows, a
#   `table.header(level: 2, ...)` row, which Typst repeats under the column
#   header (see `.typst_topic_line_defs()` for how a repeat is marked).

# The continuation mark, in two steps that keep it from ever costing a table
# height or a refusal:
#
# * Whether a repeat shows the mark is decided where the repeat is drawn,
#   out of the flow (`tabtibble-topic-room`): it does when the text with the
#   mark is no taller, at the width the cell has, than the text alone, which
#   is what the cell has in the flow. A mark follows its text after a space,
#   so a mark that does not fit the text's last line takes a line of its own
#   and is left out; it is never squeezed in over the next column.
# * Whether the columns are wide enough for that is the table's own choice,
#   made once (`.typst_topic_call()`): where the table with room for every
#   mark is no wider than the place it is written in, a topic column asks
#   for the width of its widest marked value and a heading line for that of
#   its marked text, each with a block of that width and no height
#   (`tabtibble-topic-claim`, `tabtibble-topic-line-claim`). A table that
#   would have to narrow a column for it asks for nothing, and is then laid
#   out exactly as it is without a mark.
#
# Neither step reads where anything was laid out, so neither can keep the
# layout from converging (see `.typst_topic_column_defs()`).

# What every table with topic columns has: the definition of the
# continuation mark and of the test for showing it, which the functions of
# the topic columns and of the heading line both use; the function that
# stands in for one of those where the table has no use for it, or is only
# measured (`tabtibble-topic-plain`: a cell, a header cell or a heading
# line as its body alone); the names of the topic columns, outer to inner,
# for the error messages and for what the table says of its form; and the
# width of the longest of some words as a cell of the table's body shows
# them (`tabtibble-topic-word-width`).
#
# That width is the one definition of "the longest word of a topic
# column's values" for every check of it: the check that refuses a column
# too narrow (`tabtibble-topic-narrow`), the probe of the "auto" layout and
# the page wrapper's decision (see `.typst_page_member()`). Outside a table
# the words are measured in the first row under the column header of a
# table of one column (with an empty column header, and no inset), so that a
# rule of the document for the cells of a table, or for that row, applies to
# them as it applies to the values, and a rule for the column header's row
# does not; inside a cell of the first row (`cell: true`), where those rules
# already apply, as they stand there.
#
# @param continued The escaped continuation mark, or `""` for none. It
#   follows a repeated value after a space.
# @param topic_cols The names of the topic columns, outer to inner.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_shared_defs <- function(continued, topic_cols) {
  c(
    sprintf("#let tabtibble-topic-continued = [%s]", if (nzchar(continued)) paste0(" ", continued) else ""),
    "#let tabtibble-topic-room(width, body, mark) = (",
    "  measure(width: width, body + mark).height <= measure(width: width, body).height + 0.01pt",
    ")",
    "#let tabtibble-topic-plain(..cell) = cell.pos().last()",
    "#let tabtibble-topic-word-width(words, cell: false) = if cell { measure(stack(..words)).width } else {",
    "  measure(table(",
    "    columns: 1, inset: 0pt, table.header(table.cell(inset: 0pt)[]), table.cell(inset: 0pt, stack(..words)),",
    "  )).width",
    "}",
    sprintf("#let tabtibble-topic-names = %s", .typst_array(.typst_string(topic_cols)))
  )
}

# The Typst functions that give the width a table has when nothing narrows
# it, written before each table that asks for room for its marks (see
# `.typst_topic_call()`).
#
# That width is the widest cell of each column, with the heading lines
# across all of them, so it is measured on a table of the column header and
# of one row for all the others: under the column header as the table has
# it, one spanning cell that is a stack of the heading lines (in a table
# that has any), and one row whose cell in each column is a stack of the
# column's cells (`tabtibble-topic-width`). Typst sizes that table's columns
# as it sizes the whole table's (the same insets, fixed widths and spanning
# cells), and lays each cell out once, not once to size its column and once
# more for its row, with no row to build for each of them.
#
# A document can give the cells of a row a text of their own (`#show
# table.cell.where(y: 0): strong` for the column header), and a cell is as
# wide as its text in its row. The column header is in the row it has in
# the table, so a rule for it is a rule for it here, and for nothing else.
# The heading lines are all in the row of the first one, and the cells of
# the other rows all in the first of those rows: what a document sets for a
# row further down by the row's number is not what they are measured with.
#
# The cells are read from the table itself (`tabtibble-topic-cells`, from
# `whole.children`): the column header as it is (the `table.header` of the
# first level), the heading lines from theirs, a rule skipped, a cell in the
# column it is in by its place in the row. Typst holds a plain cell as a
# `table.cell` with nothing but its body. A cell with anything else set that
# is not a heading line as this package writes one (across all the columns,
# with its alignment) can only come from a raw column and can be anything: a
# table with one has no cells to give (`none`), and is measured whole.
#
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_width_defs <- function() {
  c(
    "#let tabtibble-topic-cells(whole) = {",
    "  let count = if type(whole.columns) == int { whole.columns } else { whole.columns.len() }",
    "  let head = ()",
    "  let columns = range(count).map(column => ())",
    "  let lines = ()",
    "  let column = 0",
    "  for child in whole.children {",
    "    let header = child.func() == table.header",
    "    if header and child.at(\"level\", default: 1) == 1 {",
    "      head.push(child)",
    "      continue",
    "    }",
    "    for cell in if header { child.children } else { (child,) } {",
    "      if cell.func() in (table.hline, table.vline) { continue }",
    "      let fields = if cell.func() == table.cell { cell.fields().keys() } else { (\"body\",) }",
    "      if fields == (\"body\",) {",
    "        columns.at(column).push(if cell.func() == table.cell { cell.body } else { cell })",
    "        column = calc.rem(column + 1, count)",
    "      } else if (cell.at(\"colspan\", default: 1) == count",
    "        and fields.all(field => field in (\"body\", \"colspan\", \"align\"))) {",
    "        lines.push(cell.body)",
    "      } else {",
    "        return none",
    "      }",
    "    }",
    "  }",
    "  (head: head, columns: columns, lines: lines)",
    "}",
    "#let tabtibble-topic-width(whole) = {",
    "  let cells = tabtibble-topic-cells(whole)",
    "  if cells == none { return measure(whole).width }",
    "  measure(table(",
    "    columns: whole.columns,",
    "    ..cells.head,",
    "    ..if cells.lines.len() > 0 { (table.cell(colspan: cells.columns.len(), stack(..cells.lines)),) },",
    "    ..cells.columns.map(column => stack(..column)),",
    "  )).width",
    "}"
  )
}

# The Typst functions behind the mark of a repeated heading line, written
# before each table that has a heading line and a mark.
#
# Typst repeats a `table.header` row as it is, so the row has to find out
# for itself whether it is a repeat. Each heading line has the number of its
# group, and a state holds, for each table being laid out, the number of its
# line laid out last: a line that finds its own number there for its own
# table is a repeat (`tabtibble-topic-line`). A table is named by the
# location of the `context` it is called in (`id`, as its rows' markers
# are; see `.typst_topic_column_defs()`), so the lines of another table laid
# out in between (a table in the page header or footer, between the pages
# of a long table) neither take a table's place in the state nor are taken
# for its repeats. A table's first line finds no entry of its own, and the
# table removes its entry after its last row (`.typst_topic_line_done()`),
# so the state holds only the tables being laid out where it is read: one
# entry for a table in the page header, however many pages it is on.
#
# As in a topic column, what a line shows cannot change the layout it was
# decided from: a line has its text in the flow, with nothing else that
# takes height (`tabtibble-topic-line-claim` only asks for width), and a
# repeat places the mark out of the flow, after a hidden copy of the text
# (which puts it at the end of the text also where the line wraps), and
# only where that adds no line. The repeat's mark is a PDF artifact, as the
# repeated header row it stands in is.
#
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_line_defs <- function() {
  c(
    "#let tabtibble-topic-line-shown = state(\"tabtibble-topic-line-shown\", ())",
    "#let tabtibble-topic-line-claim(group, body) = stack(body, context block(",
    "  width: measure(body + strong(tabtibble-topic-continued)).width,",
    "  height: 0pt,",
    "))",
    "#let tabtibble-topic-line(id, group, body, claim: false) = {",
    "  context if (id, group) in tabtibble-topic-line-shown.get() {",
    "    place(top + left, layout(size => if tabtibble-topic-room(size.width, body, strong(tabtibble-topic-continued)) {",
    "      pdf.artifact(hide(body) + strong(tabtibble-topic-continued))",
    "    }))",
    "  }",
    "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id) + ((id, group),))",
    "  if claim { tabtibble-topic-line-claim(group, body) } else { body }",
    "}"
  )
}

# The Typst source, in a table's call, that removes the table's entry from
# the state of its heading lines after its last row (see
# `.typst_topic_line_defs()`).
#
# @returns One line of Typst source.
# @keywords internal
.typst_topic_line_done <- function() {
  "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))"
}

# The Typst functions behind a topic column shown as a column, written
# before each table that can have one.
#
# Which rows start a page (or a page column) is worked out once for the
# whole table, and the cells are told: each row has one marker, in its first
# topic cell (`tabtibble-topic-row`, metadata that shows nothing), and the
# `context` the table is written in (see `.typst_topic_call()`) asks where
# the table's markers were laid out. A row starts a page when its marker is
# on another page than the marker of the row above, or higher up the same
# page (`tabtibble-topic-starts`).
#
# A marker says which table it is of and which of the table's rows. The
# table is named by where it is written: the location of the `context` it
# is called in, which the cells are given and which every printed copy of a
# table has for itself. In the order of a document the markers of two
# tables can lie among each other (a table in the page header is written
# again between the rows of a table that runs over pages, and a cell can
# hold a table), and anything can carry the label, so a table takes a
# marker for its own by that name alone, and a row's marker by the row's
# number. The two kinds of cell:
#
# * `tabtibble-topic-first`, a group's first row: the value.
# * `tabtibble-topic-more`, every other row: the value hidden, and over it
#   the value again, visible, when its row starts a page, with the mark
#   where the mark adds no line (`tabtibble-topic-room`).
#
# A cell has no `context` of its own for this: cells that each read a state
# written by the cell above cost a layout pass of the whole table for every
# step from where a row is to what its cell shows, with every cell worked
# out again in each pass, which is several times the layout of a plain
# table.
#
# Typst lays a document out repeatedly until what `context` reads stops
# changing, gives up after five passes, and then writes a wrong PDF with
# only a warning. So what a cell shows must never change the layout it was
# decided from. That holds by construction, not by the values being short:
#
# * The content a `-more` cell has in the flow is the same whatever it
#   shows: the hidden value, without the mark. The visible repeat is placed
#   out of the flow, exactly over the hidden one, and takes no space. So
#   every row of a group is as tall as its topic value, also where the value
#   wraps, and exactly as tall as in a table without a mark. The markers
#   are where they are whichever rows are told that they start a page: the
#   first layout already has every row in its final place, and the second
#   shows the repeats.
# * Every topic cell is one unbreakable block. Typst then never splits a row
#   across pages because of its topic cell (it moves the row), so the repeat
#   and the hidden value under it are always in one piece on one page.
#   (Without this the two are not interchangeable: Typst breaks a row whose
#   cell holds only hidden lines differently from one with visible lines.)
#
# Two things Typst cannot lay out right are refused with a compile error
# that says what to do, instead of running off the page or over the next
# column. Both are about the values; the mark is never the cause:
#
# * a topic value that runs past the page's bottom margin: Typst moves an
#   unbreakable block that does not fit what is left of a page to the top
#   of the next, and lets one that does not fit there either run off it
#   (`tabtibble-topic-fits`, in a group's first cell and in a cell that
#   starts a page, compares where the cell is on its page and the height of
#   its value, at the width its column got, with the page's height less its
#   bottom margin and less the cell's bottom inset, which the row needs
#   under the value; a page of automatic height has no bottom to run past);
# * a topic column narrower than the longest word of its values, as Typst
#   lets a word that does not fit its column run over the next one
#   (`tabtibble-topic-narrow`, in the column's cell of the table's first
#   row, checks the words as a cell of the body shows them, not as the
#   column header would; a word is what stands between spaces, and a topic
#   cell does not
#   hyphenate, whatever the document does, so that a word is one piece in
#   every document).
#
# A message names the table by its caption when it has one, and says that
# the other columns take the table's whole width instead of printing a
# width below zero.
#
# The repeated value is a PDF artifact, like a repeated table header: a
# screen reader reads each value once, in its group's first row.
#
# A `level` is the number of a topic column among all the table's topic
# columns, outer to inner, whichever of them are shown as columns; `marked`
# is the level of the first one that is, whose cells have the row's marker.
#
# @param words The words the values of each topic column need room for, one
#   string of Typst source per topic column (see `.typst_topic_words()`).
# @param repeats The values of each topic column that a table with room
#   gives the width of, with the mark: those of the cells that can show a
#   repeat, one Typst array of content per topic column (see
#   `.typst_content_array()`), an empty one for a column that asks for
#   nothing.
# @param caption The table's caption, for the error messages, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_column_defs <- function(words, repeats, caption = NULL) {
  where <- if (is.null(caption)) "" else paste0("in the table \"", caption, "\", ")
  c(
    sprintf("#let tabtibble-topic-where = %s", .typst_string(where)),
    "#let tabtibble-topic-words = (",
    paste0("  ", words, ","),
    ")",
    "#let tabtibble-topic-repeats = (",
    paste0("  ", repeats, ","),
    ")",
    "#let tabtibble-topic-row(id, row) = [#metadata((table: id, row: row))<tabtibble-topic-row>]",
    "#let tabtibble-topic-starts(id, rows) = {",
    "  let places = (none,) * rows",
    "  for marker in query(selector(<tabtibble-topic-row>).after(here())) {",
    "    let value = marker.value",
    "    if type(value) != dictionary or value.at(\"table\", default: none) != id { continue }",
    "    if places.at(value.row - 1) == none { places.at(value.row - 1) = marker.location().position() }",
    "  }",
    "  range(rows).map(row => {",
    "    let place = places.at(row)",
    "    let above = if row > 0 { places.at(row - 1) }",
    "    place != none and (above == none or place.page != above.page or place.y < above.y)",
    "  })",
    "}",
    "#let tabtibble-topic-fits(level, body) = place(top + left, layout(size => context {",
    "  let (width, height) = if page.flipped { (page.height, page.width) } else { (page.width, page.height) }",
    "  if height != auto {",
    "    let margin = page.margin",
    "    if type(margin) == dictionary { margin = margin.at(\"bottom\", default: auto) }",
    "    if margin == auto { margin = 2.5 / 21 * if width == auto { height } else { calc.min(width, height) } }",
    "    let margin = 0% + margin",
    "    let inset = table.inset",
    "    if type(inset) == dictionary { inset = inset.bottom }",
    "    let room = (height - margin.ratio * height - margin.length.to-absolute() - (0% + inset).length.to-absolute()",
    "      - here().position().y)",
    "    let needed = measure(width: size.width, body).height",
    "    assert(needed <= room + 0.01pt, message: \"tabtibble: \" + tabtibble-topic-where + \"a value of the topic column \"",
    "      + repr(tabtibble-topic-names.at(level - 1)) + \" is too tall for the page. A topic value is kept in one piece:\"",
    "      + \" this one needs \" + repr(needed) + \" and the page has \" + repr(room) + \" for it. Shorten it, give the table\"",
    "      + \" more width, or put topic columns in the heading line (the table's tabtibble_topic_layout attribute).\")",
    "  }",
    "}))",
    "#let tabtibble-topic-claim(level, body) = stack(body, context block(",
    "  width: measure(stack(..tabtibble-topic-repeats.at(level - 1).map(value => value + tabtibble-topic-continued))).width,",
    "  height: 0pt,",
    "))",
    "#let tabtibble-topic-narrow(level) = place(top + left, layout(size => {",
    "  let needed = tabtibble-topic-word-width(tabtibble-topic-words.at(level - 1), cell: true)",
    "  assert(needed <= size.width + 0.01pt, message: \"tabtibble: \" + tabtibble-topic-where + \"the topic column \"",
    "    + repr(tabtibble-topic-names.at(level - 1)) + \" is narrower than the longest word of its values, which needs \"",
    "    + repr(needed) + \" \" + if size.width > 0pt { \"of \" + repr(size.width) } else {",
    "      \"where the other columns already take the table's whole width\"",
    "    } + \". Shorten it, give the table more width, or put topic columns in the heading line (the table's\"",
    "    + \" tabtibble_topic_layout attribute).\")",
    "}))",
    "#let tabtibble-topic-head(level, body, claim: false) = if claim { tabtibble-topic-claim(level, body) } else { body }",
    "#let tabtibble-topic-first(id, marked, row, level, body) = block(breakable: false, {",
    "  set text(hyphenate: false)",
    "  if row == 1 { tabtibble-topic-narrow(level) }",
    "  tabtibble-topic-fits(level, body)",
    "  if level == marked { tabtibble-topic-row(id, row) }",
    "  body",
    "})",
    "#let tabtibble-topic-more(id, starts, marked, row, level, body) = block(breakable: false, {",
    "  set text(hyphenate: false)",
    "  if starts.at(row - 1, default: false) {",
    "    place(top + left, pdf.artifact(layout(size => {",
    "      body",
    "      if tabtibble-topic-room(size.width, body, tabtibble-topic-continued) { tabtibble-topic-continued }",
    "    })))",
    "    tabtibble-topic-fits(level, body)",
    "  }",
    "  if level == marked { tabtibble-topic-row(id, row) }",
    "  hide(body)",
    "})"
  )
}

# The distinct values of a topic column and, for each row, which of them the
# row has. A missing value and an empty one are two values: they are two
# groups, and a heading line names them differently.
#
# @param text The column's escaped cell texts, one per row.
# @param missing Whether each row's value is missing.
# @returns A list of `index` (for each row, the place of its value among the
#   distinct ones, counted from 0 as Typst counts), and the distinct values'
#   `text` and `missing`.
# @keywords internal
.typst_topic_distinct <- function(text, missing) {
  key <- paste(missing, text)
  first <- !duplicated(key)
  list(index = match(key, key[first]) - 1L, text = text[first], missing = missing[first])
}

# The data of a table with topic columns, written once for every form the
# table can take (see `.typst_topic_builder()`): the topic columns' header
# cells, their distinct values as a cell shows them and as a heading line
# does, and the rows.
#
# A row is `(start, topics, data)`: the level of the outermost topic column
# whose group the row starts (one more than the number of topic columns for
# a row that starts none: a row that starts a group starts one in every
# column inside it), for each topic column the place of the row's value
# among the column's distinct values, and the row's data cells.
#
# @param heads The header cells of the topic columns, as Typst content.
# @param values,pieces For each topic column, its distinct values as a
#   Typst array of content (see `.typst_array()`): as a cell shows them, and
#   as a heading line does.
# @param start,index,cells For each row: `start`; a matrix of the places of
#   its topic values, one column per topic column; and its data cells, as
#   one Typst array per row.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_data <- function(heads, values, pieces, start, index, cells) {
  c(
    sprintf("#let tabtibble-topic-heads = %s", .typst_array(heads)),
    "#let tabtibble-topic-values = (",
    paste0("  ", values, ","),
    ")",
    "#let tabtibble-topic-pieces = (",
    paste0("  ", pieces, ","),
    ")",
    "#let tabtibble-topic-rows = (",
    sprintf(
      "  (%d, %s, %s),", start,
      apply(index, 1, .typst_array),
      cells
    ),
    ")"
  )
}

# The Typst function that builds a table with topic columns in one of its
# forms, from the table's data (see `.typst_topic_data()`).
#
# The form is the number of outermost topic columns that are in the heading
# line; the others are columns, at the left. So the rows are written once,
# and "column" (form 0), "header" (every topic column) and a mixed layout
# are one table built three ways. A heading line stands above each row that
# starts a group of a topic column in it, with the values of those columns
# joined by ", "; a topic cell is a group's first where its row starts a
# group of its column, and otherwise one that can show a repeat.
#
# What the cells, the header cells and the heading lines are is given by
# the caller (see `.typst_topic_call()`): the real functions, or plain ones
# where the table is only measured.
#
# @param n_topic The number of topic columns.
# @param tracks The Typst track sizes of the data columns, as one Typst
#   array.
# @param align The alignment of each data column.
# @param header_cols The number of leading data columns that label their
#   rows.
# @param heads The header cells of the data columns, as Typst content.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_builder <- function(n_topic, tracks, align, header_cols, heads) {
  n_data <- length(heads)
  c(
    "#let tabtibble-topic-table(form, first, more, head, line) = {",
    "  let cells = ()",
    "  let group = 0",
    "  for (number, row) in tabtibble-topic-rows.enumerate(start: 1) {",
    "    let (start, topics, data) = row",
    "    if start <= form {",
    "      group += 1",
    # `align: left` because a spanning cell otherwise takes the alignment of
    # the first column it covers (right, for a numeric column).
    sprintf("      cells.push(table.header(level: 2, table.cell(colspan: %d - form, align: left, line(group, strong(", n_topic + n_data),
    "        range(form).map(level => tabtibble-topic-pieces.at(level).at(topics.at(level))).join([, ]),",
    "      )))))",
    "    }",
    sprintf("    for level in range(form, %d) {", n_topic),
    "      let value = tabtibble-topic-values.at(level).at(topics.at(level))",
    "      cells.push(if start <= level + 1 { first(number, level + 1, value) } else { more(number, level + 1, value) })",
    "    }",
    "    for cell in data { cells.push(cell) }",
    "  }",
    "  table(",
    sprintf("    columns: (auto,) * (%d - form) + %s,", n_topic, tracks),
    sprintf("    align: (left,) * (%d - form) + %s,", n_topic, .typst_array(align)),
    if (header_cols > 0) sprintf("    table.vline(x: %d - form),", n_topic + header_cols),
    "    table.header(",
    "      repeat: true,",
    sprintf("      ..range(form, %d).map(level => head(level + 1, tabtibble-topic-heads.at(level))),", n_topic),
    if (n_data > 0) paste0("      ", paste0(heads, ",", collapse = " ")),
    "      table.hline(),",
    "    ),",
    "    ..cells,",
    "    table.hline(),",
    "  )",
    "}"
  )
}

# The Typst source that writes a table with topic columns in a form: the
# call of the table's function (see `.typst_topic_builder()`) with what it
# has to be told first.
#
# * A table with a topic column shown as a column, or with heading lines
#   that have a mark, is called in a `context`. Its location is the table's
#   name (`id`), which every topic cell is given for its row's marker and
#   every heading line for its entry in the lines' state (removed again
#   after the table, see `.typst_topic_line_defs()`). With a topic column,
#   the context is where the rows that start a page are found
#   (`tabtibble-topic-starts`, for as many rows as the table has) and given
#   to the cells that can show a repeat.
# * A table that asks for room for its marks is called twice. The first call
#   is only measured for the width it has when nothing narrows it
#   (`tabtibble-topic-width`, see `.typst_topic_width_defs()`), with
#   functions that write plain cells (nothing in it reads where it is laid
#   out) and header cells and heading lines that ask for the room of their
#   marks. The second writes the table, with the real functions; its header
#   cells and heading lines ask too when the measured table is no wider than
#   the place the table is written in.
#
# A table asks only when it measures at least 0.01pt narrower than that
# place: widths that add up to the place's width within rounding give the
# room up, where Typst might otherwise narrow a column for it.
#
# Before the table, one element of metadata, which shows nothing, says what
# the table is and which form it has, for a program that asks
# (`query(<tabtibble-topic-form>)`): its caption, the layout asked for, and
# the names of the topic columns in the heading line and of those shown as
# columns.
#
# @param form The form: the number of topic columns in the heading line.
# @param n_topic The number of topic columns.
# @param marked_lines Whether the heading lines have a mark.
# @param asks Whether the table asks for room for its marks.
# @param rows The number of rows of the table.
# @param asked The layout asked for, one value per topic column or one for
#   all.
# @param caption The table's caption, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_call <- function(form, n_topic, marked_lines, asks, rows, asked, caption = NULL) {
  columns <- form < n_topic
  marked_lines <- marked_lines && form > 0
  measured <- c(
    "tabtibble-topic-plain", "tabtibble-topic-plain",
    if (columns) "tabtibble-topic-claim" else "tabtibble-topic-plain",
    if (marked_lines) "tabtibble-topic-line-claim" else "tabtibble-topic-plain"
  )
  written <- c(
    if (columns) sprintf("tabtibble-topic-first.with(id, %d)", form + 1L) else "tabtibble-topic-plain",
    if (columns) sprintf("tabtibble-topic-more.with(id, starts, %d)", form + 1L) else "tabtibble-topic-plain",
    if (!columns) "tabtibble-topic-plain" else if (asks) "tabtibble-topic-head.with(claim: claim)" else "tabtibble-topic-head",
    if (!marked_lines) {
      "tabtibble-topic-plain"
    } else if (asks) {
      "tabtibble-topic-line.with(id, claim: claim)"
    } else {
      "tabtibble-topic-line.with(id)"
    }
  )
  # The table is named by the location of its context where its topic
  # cells or its marked heading lines need the name. A table that asks has
  # a mark to ask room for, on a topic column or a heading line, so it is
  # named too.
  named <- columns || marked_lines
  around <- if (asks) {
    c("#layout(size => context {", "})")
  } else if (named) {
    c("#context {", "}")
  } else {
    c("#{", "}")
  }
  c(
    around[[1]],
    if (asks) {
      c(
        "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
        sprintf("    %d,", form),
        paste0("    ", measured, ","),
        "  )) + 0.01pt <= size.width"
      )
    },
    if (named) "  let id = here()",
    if (columns) sprintf("  let starts = tabtibble-topic-starts(id, %d)", rows),
    .typst_topic_record(as.character(form), asked, caption),
    "  tabtibble-topic-table(",
    sprintf("    %d,", form),
    paste0("    ", written, ","),
    "  )",
    if (marked_lines) .typst_topic_line_done(),
    around[[2]]
  )
}

# The Typst source of the metadata that says what a table is and which form
# it has (see `.typst_topic_call()`).
#
# @param form The form, as Typst source: a number, or the name of the
#   variable that holds it.
# @inheritParams .typst_topic_call
# @returns One line of Typst source.
# @keywords internal
.typst_topic_record <- function(form, asked, caption = NULL) {
  sprintf(
    paste0(
      "  [#metadata((caption: %s, asked: %s, heading: tabtibble-topic-names.slice(0, %s),",
      " columns: tabtibble-topic-names.slice(%s)))<tabtibble-topic-form>]"
    ),
    if (is.null(caption)) "none" else .typst_string(caption),
    .typst_array(.typst_string(asked)), form, form
  )
}

# The Typst functions behind the "auto" topic layout, which finds the form
# of a table where the table is written: the first form, from every topic
# column a column on, that the table can be laid out in. Each further form
# has one more of the outermost topic columns in the heading line.
#
# A table with a topic column as a column is refused when the column is
# narrower than the longest word of its values, or when one of its values
# is taller than a page has room for (see `.typst_topic_column_defs()`).
# Both depend on the width Typst gives the column, so Typst is asked
# (`tabtibble-topic-form-fits`): a probe table with the columns of the form
# is measured in the width the table has. Its first row is the form's column
# header, as the table has it. A second row has the form's heading lines:
# in a block of no height a stack of them, and a block as tall as the
# tallest of them at the width they got. In the last row, each cell holds,
# in a block of no height, a stack of the cells of its column, which gives
# the column the width it has in the table itself (see
# `.typst_topic_width_defs()`), and each topic column has under it a block
# that sees the width the column got: a block taller than any page when the
# column is narrower than its longest word, and otherwise one as tall as the
# column's tallest value at that width. So the probe is as tall as the
# column header, the tallest
# heading line and the tallest row a page of the table can start with, and
# the form fits when that is no more than the page has between its margins;
# on a page of automatic height, when no column is too narrow.
#
# With heading lines this errs to one side only: the tallest line and the
# tallest value need not be of the same group, so a form can be passed over
# that would have been laid out, and never one taken that is refused. A
# table whose cells cannot be read one by one (a raw cell that is a
# `table.cell` of its own) is not probed, and takes the last form.
#
# Nothing here reads where anything was laid out: the form depends on the
# table's cells and on the width and the page it is written in, and on
# nothing the form changes.
#
# @param n_topic The number of topic columns.
# @param last The last form the table can take: the number of topic columns
#   that can be in the heading line.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_auto_defs <- function(n_topic, last) {
  c(
    "#let tabtibble-topic-tallest(width, bodies) = calc.max(0pt, ..bodies.map(body => measure(width: width, body).height))",
    "#let tabtibble-topic-form-fits(form, avail) = {",
    "  let whole = tabtibble-topic-table(",
    "    form, tabtibble-topic-plain, tabtibble-topic-plain, tabtibble-topic-plain, tabtibble-topic-plain,",
    "  )",
    "  let cells = tabtibble-topic-cells(whole)",
    "  if cells == none { return false }",
    "  let count = cells.columns.len()",
    "  let word-widths = tabtibble-topic-words.map(words => tabtibble-topic-word-width(words))",
    "  let probe = table(",
    "    columns: whole.columns,",
    "    ..cells.head,",
    "    ..if cells.lines.len() > 0 {",
    "      (table.cell(colspan: count, stack(",
    "        block(height: 0pt, stack(..cells.lines)),",
    "        layout(size => block(height: tabtibble-topic-tallest(size.width, cells.lines))),",
    "      )),)",
    "    },",
    "    ..range(count).map(column => stack(",
    "      block(height: 0pt, stack(..cells.columns.at(column))),",
    sprintf("      ..if column < %d - form {", n_topic),
    "        (layout(size => {",
    "          let needed = word-widths.at(form + column)",
    "          if needed > size.width + 0.01pt { block(height: 1000000000pt) } else {",
    "            block(height: tabtibble-topic-tallest(size.width, tabtibble-topic-values.at(form + column).map(value => {",
    "              set text(hyphenate: false)",
    "              value",
    "            })))",
    "          }",
    "        }),)",
    "      },",
    "    )),",
    "  )",
    "  let tall = measure(width: avail, probe).height",
    "  let (width, height) = if page.flipped { (page.height, page.width) } else { (page.width, page.height) }",
    "  if height == auto { return tall < 100000000pt }",
    "  let margins = 0pt",
    "  for side in (\"top\", \"bottom\") {",
    "    let margin = page.margin",
    "    if type(margin) == dictionary { margin = margin.at(side, default: auto) }",
    "    if margin == auto { margin = 2.5 / 21 * if width == auto { height } else { calc.min(width, height) } }",
    "    let margin = 0% + margin",
    "    margins += margin.ratio * height + margin.length.to-absolute()",
    "  }",
    "  tall <= height - margins + 0.01pt",
    "}",
    "#let tabtibble-topic-fitting(avail) = {",
    "  let form = 0",
    sprintf("  while form < %d and not tabtibble-topic-form-fits(form, avail) { form += 1 }", last),
    "  form",
    "}"
  )
}

# The Typst source that writes a table in the form found where it is written
# (see `.typst_topic_auto_defs()`), as `.typst_topic_call()` writes one in
# a form known beforehand.
#
# @param marked_lines Whether the heading lines have a mark.
# @param asks Whether the table asks for room for its marks.
# @param rows The number of rows of the table.
# @param caption The table's caption, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_auto_call <- function(marked_lines, asks, rows, caption = NULL) {
  c(
    "#layout(size => context {",
    "  let form = tabtibble-topic-fitting(size.width)",
    if (asks) {
      c(
        "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
        "    form,",
        "    tabtibble-topic-plain,",
        "    tabtibble-topic-plain,",
        "    tabtibble-topic-claim,",
        sprintf("    %s,", if (marked_lines) "tabtibble-topic-line-claim" else "tabtibble-topic-plain"),
        "  )) + 0.01pt <= size.width"
      )
    },
    "  let id = here()",
    sprintf("  let starts = tabtibble-topic-starts(id, %d)", rows),
    .typst_topic_record("form", "auto", caption),
    "  tabtibble-topic-table(",
    "    form,",
    "    tabtibble-topic-first.with(id, form + 1),",
    "    tabtibble-topic-more.with(id, starts, form + 1),",
    sprintf("    tabtibble-topic-head%s,", if (asks) ".with(claim: claim)" else ""),
    sprintf(
      "    %s,",
      if (!marked_lines) "tabtibble-topic-plain" else if (asks) "tabtibble-topic-line.with(id, claim: claim)" else "tabtibble-topic-line.with(id)"
    ),
    "  )",
    if (marked_lines) .typst_topic_line_done(),
    "})"
  )
}

# The values a topic column can show again with the mark: those of the
# cells that are not a group's first and have something to show (a mark
# stands on its value's last line, and an empty value has none).
#
# @param values The column's escaped values, one per row.
# @param starts Whether each row starts a group of the column.
# @returns A character vector, each value once.
# @keywords internal
.typst_topic_repeat_values <- function(values, starts) {
  values <- values[!starts]
  unique(values[!.typst_is_blank(values)])
}

# The words of texts, as a Typst array of content: what
# `tabtibble-topic-narrow` measures to see that a topic column is wide enough
# for its values. A word is what stands between spaces, tabs and line ends,
# where Typst can break a line; a no-break space keeps its words together
# here as it does there.
#
# @param texts Escaped texts: a column's cell texts.
# @returns A single string of Typst source; for no words at all, an empty
#   array.
# @keywords internal
.typst_topic_words <- function(texts) {
  words <- unlist(strsplit(texts, "[ \t\r\n\f\v]+"))
  .typst_content_array(words[nzchar(words)])
}

# The words of escaped texts written strong (as a column header and a
# heading line write them), as one Typst array of content.
#
# @param texts Escaped texts.
# @returns A single string of Typst source.
# @keywords internal
.typst_strong_word_array <- function(texts) {
  words <- unlist(strsplit(texts, "[ \t\r\n\f\v]+"))
  words <- words[nzchar(words)]
  .typst_content_array(sprintf("*%s*", words))
}

# The words of each column's header (its name, written strong), one Typst
# array of content per column.
#
# @param names The column names.
# @returns A character vector, one string of Typst source per name.
# @keywords internal
.typst_header_words <- function(names) {
  vapply(escape_typst(names), .typst_strong_word_array, character(1), USE.NAMES = FALSE)
}

# Texts as a Typst array of content, each text once.
#
# @param texts Escaped texts.
# @returns A single string of Typst source: `([a], [b],)`, or `()` for no
#   texts.
# @keywords internal
.typst_content_array <- function(texts) {
  texts <- unique(texts)
  if (length(texts) == 0) {
    return("()")
  }
  sprintf("(%s)", paste0("[", texts, "],", collapse = " "))
}

# A column's cells as Typst markup: each cell's display text, formatted on
# its own (formatting the column as a whole would give numbers a common
# number of decimals) and then escaped, whatever the column's type, so
# that a cell shows the characters of its text: the `-` of a text or of a
# date stays a hyphen-minus.
#
# A number is the exception. In a numeric column (`is.numeric()`, the
# columns that are right-aligned by default) the `-` of a number's sign and
# of its exponent is written as the minus sign, U+2212, with the escape
# Typst markup has for a character by its number. So which `-` is a minus
# is decided here, by the column's type, and not by Typst reading the text.
#
# @param x A column.
# @param raw Whether the column's cells are Typst markup already, written
#   as given.
# @returns A character vector, one element per cell.
# @keywords internal
.typst_column_text <- function(x, raw = FALSE) {
  text <- vapply(seq_along(x), function(i) .format_typst_cell(x[i]), character(1))
  if (raw) {
    return(text)
  }
  text <- escape_typst(text)
  if (is.numeric(x)) {
    text <- gsub("\\-", "\\u{2212}", text, fixed = TRUE)
  }
  text
}

# Items of Typst source as a Typst array.
#
# @param items A character vector of Typst source.
# @returns A single string: `(a, b,)`, or `()` for no items.
# @keywords internal
.typst_array <- function(items) {
  if (length(items) == 0) {
    return("()")
  }
  sprintf("(%s)", paste0(items, ",", collapse = " "))
}

# The values of a topic column as a heading line shows them. A line has the
# values of all the topic columns in it, outer to inner, joined by ", ".
#
# A value with nothing to show is written as "(missing)" when it is
# missing and as "(blank)" when it is empty or only spaces. In a column, an
# empty cell under the column's name says that; in a line, an empty place
# between commas does not, and a line with nothing in it is not valid Typst
# strong text. The two differ so that a missing and an empty value, which
# are two groups, do not make two lines that read the same.
#
# @param name The escaped name of the topic column.
# @param values Its escaped values.
# @param labels Whether each value is preceded by the column's name.
# @param missing Whether each value is missing.
# @returns A character vector of Typst markup, one element per value.
# @keywords internal
.typst_topic_pieces <- function(name, values, labels, missing = rep(FALSE, length(values))) {
  values[.typst_is_blank(values)] <- "(blank)"
  values[missing] <- "(missing)"
  if (labels) sprintf("%s: %s", name, values) else values
}

# The characters that show nothing: spaces of every kind (the no-break
# space among them, which `trimws()` leaves), line ends, and the control
# and format characters, such as a zero-width space. One definition, for
# every place that asks whether a text has anything to show.
.typst_blank_chars <- "[\\s\\p{Z}\\p{Cc}\\p{Cf}]"

# Whether texts have nothing to show: no character, or only blank ones.
#
# @param x A character vector, without missing values.
# @returns A logical vector.
# @keywords internal
.typst_is_blank <- function(x) {
  !nzchar(.typst_trim(x))
}

# Texts without the blank characters at their start and end.
#
# @param x A character vector.
# @returns `x`, each element trimmed.
# @keywords internal
.typst_trim <- function(x) {
  gsub(sprintf("^%s+|%s+$", .typst_blank_chars, .typst_blank_chars), "", x, perl = TRUE)
}

# A Typst string literal.
#
# @param x A character vector.
# @returns Each element of `x` in double quotes, with its backslashes and
#   double quotes escaped.
# @keywords internal
.typst_string <- function(x) {
  sprintf("\"%s\"", gsub("\"", "\\\"", gsub("\\", "\\\\", x, fixed = TRUE), fixed = TRUE))
}

#' Resolve per-column Typst table alignment
#'
#' @param x A data.frame (the data columns only, i.e. with any `topic_cols`
#'   already removed).
#' @param align `NULL` to use the default (numeric columns right-aligned,
#'   everything else left), or the `"tabtibble_align"` attribute set by the
#'   caller: a character vector of `"left"`/`"right"`/`"center"`, either
#'   named by column or in column order.
#' @returns A character vector of Typst alignment keywords, one per column
#'   of `x`.
#' @keywords internal
resolve_typst_align <- function(x, align = NULL) {
  cols <- names(x)
  if (is.null(align)) {
    return(vapply(x, function(col) if (is.numeric(col)) "right" else "left", character(1)))
  }
  if (!is.null(names(align))) {
    missing_cols <- setdiff(cols, names(align))
    if (length(missing_cols) > 0) {
      stop(
        sprintf("`tabtibble_align` is missing an entry for column(s): %s", paste(sQuote(missing_cols), collapse = ", ")),
        call. = FALSE
      )
    }
    align <- align[cols]
  } else if (length(align) != length(cols)) {
    stop("`tabtibble_align` must be named, or the same length as the number of (non-topic) columns.", call. = FALSE)
  }
  if (!all(align %in% c("left", "right", "center"))) {
    stop("`tabtibble_align` values must be \"left\", \"right\", or \"center\".", call. = FALSE)
  }
  unname(align)
}

# One cell's display text: NA becomes empty (Typst renders an empty cell,
# as `knitr::kable()` does for NA by default), everything else via
# `format()` so numeric columns keep ordinary R formatting.
.format_typst_cell <- function(x) {
  out <- format(x, trim = TRUE, justify = "none")
  out[is.na(x)] <- ""
  out
}

# `#table(...)` column spec cells: `[label]`, `[label], colspan: n` is not
# how Typst positional table cells take extra arguments -- a colspan needs
# `table.cell(colspan: n)[label]`.
.typst_cell <- function(label) {
  sprintf("[%s]", label)
}

.typst_header_cell <- function(label, bold = TRUE) {
  if (bold) sprintf("[*%s*]", label) else sprintf("[%s]", label)
}

#' Resolve per-column Typst column widths
#'
#' @param x A data.frame (the data columns only).
#' @param widths `NULL` for Typst's automatic widths, or the
#'   `"tabtibble_widths"` attribute: Typst track sizes (`"auto"`, a length
#'   such as `"3cm"`, `".5in"`, or `"40%"`, or a fraction such as `"2fr"`),
#'   either all named by column (each column once, no other names) or none
#'   named, in column order.
#' @param n_lead The number of columns written before the data columns
#'   (topic columns shown as columns); each takes its automatic width.
#' @returns The Typst `columns:` value: the number of columns when `widths`
#'   is `NULL`, otherwise a Typst array of track sizes.
#' @keywords internal
resolve_typst_widths <- function(x, widths = NULL, n_lead = 0L) {
  cols <- names(x)
  if (is.null(widths)) {
    return(as.character(length(cols) + n_lead))
  }
  if (!is.character(widths)) {
    stop("`tabtibble_widths` must be a character vector of Typst track sizes.", call. = FALSE)
  }
  width_names <- names(widths)
  if (!is.null(width_names)) {
    if (any(is.na(width_names) | !nzchar(width_names))) {
      stop("`tabtibble_widths` must name every width or none of them.", call. = FALSE)
    }
    dup <- unique(width_names[duplicated(width_names)])
    if (length(dup) > 0) {
      stop(sprintf("`tabtibble_widths` names column(s) more than once: %s", paste(sQuote(dup), collapse = ", ")), call. = FALSE)
    }
    unknown <- setdiff(width_names, cols)
    if (length(unknown) > 0) {
      stop(
        sprintf("`tabtibble_widths` names column(s) that are not data columns: %s", paste(sQuote(unknown), collapse = ", ")),
        call. = FALSE
      )
    }
    missing_cols <- setdiff(cols, width_names)
    if (length(missing_cols) > 0) {
      stop(
        sprintf("`tabtibble_widths` is missing an entry for column(s): %s", paste(sQuote(missing_cols), collapse = ", ")),
        call. = FALSE
      )
    }
    widths <- widths[cols]
  } else if (length(widths) != length(cols)) {
    stop("`tabtibble_widths` must be named, or the same length as the number of (non-topic) columns.", call. = FALSE)
  }
  valid <- !is.na(widths) & grepl("^(auto|([0-9]+(\\.[0-9]+)?|\\.[0-9]+)(pt|mm|cm|in|em|%|fr))$", widths)
  if (!all(valid)) {
    stop(
      sprintf(
        paste(
          "`tabtibble_widths` values must be Typst track sizes (\"auto\", a length such as \"3cm\", \".5in\",",
          "or \"40%%\", or a fraction such as \"2fr\"): %s"
        ),
        paste(sQuote(widths[!valid]), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  sprintf("(%s,)", paste(c(rep("auto", n_lead), unname(widths)), collapse = ", "))
}

#' Resolve the number of leading row-header columns
#'
#' @param x A data.frame (the data columns only).
#' @param header_cols `NULL` (none), or the `"tabtibble_header_cols"`
#'   attribute: the number of leading data columns that label their rows.
#' @returns A single integer, `0` when there are none.
#' @keywords internal
resolve_typst_header_cols <- function(x, header_cols = NULL) {
  if (is.null(header_cols)) {
    return(0L)
  }
  ok <- is.numeric(header_cols) && length(header_cols) == 1 && !is.na(header_cols) &&
    header_cols == round(header_cols) && header_cols >= 0 && header_cols < ncol(x)
  if (!ok) {
    if (ncol(x) == 0) {
      stop("`tabtibble_header_cols` cannot be set on a table whose every column is a topic column.", call. = FALSE)
    }
    stop(
      sprintf(
        "`tabtibble_header_cols` must be a single whole number from 0 to %d (one less than the number of (non-topic) columns).",
        ncol(x) - 1L
      ),
      call. = FALSE
    )
  }
  as.integer(header_cols)
}

#' Resolve whether topic headers name their column
#'
#' @param topic_labels `NULL` (no), or the `"tabtibble_topic_labels"`
#'   attribute: a single `TRUE` or `FALSE`.
#' @returns `TRUE` or `FALSE`.
#' @keywords internal
resolve_typst_topic_labels <- function(topic_labels = NULL) {
  if (is.null(topic_labels)) {
    return(FALSE)
  }
  if (!is.logical(topic_labels) || length(topic_labels) != 1 || is.na(topic_labels)) {
    stop("`tabtibble_topic_labels` must be a single TRUE or FALSE.", call. = FALSE)
  }
  topic_labels
}

#' Resolve where a table shows each of its topic columns
#'
#' @param topic_layout `NULL` (every topic column a column), or the
#'   `"tabtibble_topic_layout"` attribute: `"column"` or `"header"`, either a
#'   single value for all the topic columns or one value for each, named by
#'   topic column or in their order; or `"auto"`, for all the topic columns.
#'   The `"header"` columns must be the outermost ones; see
#'   `render_typst_table()`.
#' @param topic_cols The topic columns, outer to inner.
#' @returns A character vector with one value for each topic column:
#'   `"column"` and `"header"`, the `"header"` values first, or `"auto"` for
#'   every one.
#' @keywords internal
resolve_typst_topic_layout <- function(topic_layout = NULL, topic_cols = character(0)) {
  n_topic <- length(topic_cols)
  if (is.null(topic_layout)) {
    return(rep("column", n_topic))
  }
  ok <- is.character(topic_layout) && length(topic_layout) > 0 && !anyNA(topic_layout) &&
    all(topic_layout %in% c("column", "header", "auto"))
  if (!ok) {
    stop(
      paste(
        "`tabtibble_topic_layout` must be \"column\" or \"header\", once for all the topic columns or once for each,",
        "or \"auto\"."
      ),
      call. = FALSE
    )
  }
  layout_names <- names(topic_layout)
  if (!is.null(layout_names)) {
    if (any(is.na(layout_names) | !nzchar(layout_names))) {
      stop("`tabtibble_topic_layout` must name every value or none of them.", call. = FALSE)
    }
    dup <- unique(layout_names[duplicated(layout_names)])
    if (length(dup) > 0) {
      stop(
        sprintf("`tabtibble_topic_layout` names column(s) more than once: %s", paste(sQuote(dup), collapse = ", ")),
        call. = FALSE
      )
    }
    unknown <- setdiff(layout_names, topic_cols)
    if (length(unknown) > 0) {
      stop(
        sprintf(
          "`tabtibble_topic_layout` names column(s) that are not topic columns: %s",
          paste(sQuote(unknown), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    missing_cols <- setdiff(topic_cols, layout_names)
    if (length(missing_cols) > 0) {
      stop(
        sprintf(
          "`tabtibble_topic_layout` is missing an entry for topic column(s): %s",
          paste(sQuote(missing_cols), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    topic_layout <- unname(topic_layout[topic_cols])
  } else if (length(topic_layout) == 1) {
    topic_layout <- rep(topic_layout, n_topic)
  } else if (length(topic_layout) != n_topic) {
    stop(
      sprintf(
        "`tabtibble_topic_layout` must be a single value, or one value for each of the %d topic column(s), named or in their order.",
        n_topic
      ),
      call. = FALSE
    )
  }
  # "auto" is one answer for the whole table: which topic columns are in
  # the heading line is found where the table is written.
  if (any(topic_layout == "auto")) {
    if (!all(topic_layout == "auto")) {
      stop(
        paste(
          "`tabtibble_topic_layout` has \"auto\" for some topic columns and \"column\" or \"header\" for others:",
          "\"auto\" is for all the topic columns of a table. Give it alone."
        ),
        call. = FALSE
      )
    }
    return(topic_layout)
  }
  in_line <- topic_layout == "header"
  # A topic column in the heading line under one that is a column.
  misplaced <- which(in_line[-1] & !in_line[-n_topic]) + 1L
  if (length(misplaced) > 0) {
    stop(
      sprintf(
        paste(
          "`tabtibble_topic_layout` puts the topic column %s in the heading line and %s, which is outside it, in a",
          "column: only the outermost topic columns can be in the heading line (\"header\" values first, then",
          "\"column\")."
        ),
        sQuote(topic_cols[[misplaced[[1]]]]), sQuote(topic_cols[[misplaced[[1]] - 1L]])
      ),
      call. = FALSE
    )
  }
  topic_layout
}

#' Resolve the mark that follows a topic value repeated on a later page
#'
#' @param topic_continued `NULL` (the default mark, `"(continued)"`), or the
#'   `"tabtibble_topic_continued"` attribute: a single string, the mark;
#'   `""` for no mark.
#' @returns The mark, escaped for Typst, or `""` for none.
#' @keywords internal
resolve_typst_topic_continued <- function(topic_continued = NULL) {
  if (is.null(topic_continued)) {
    return("(continued)")
  }
  if (!is.character(topic_continued) || length(topic_continued) != 1 || is.na(topic_continued)) {
    stop("`tabtibble_topic_continued` must be a single string (\"\" for no mark).", call. = FALSE)
  }
  escape_typst(.typst_trim(topic_continued))
}

#' Resolve the caption that names a table in its compile errors
#'
#' @param caption `NULL`, or the table's caption.
#' @returns The caption as a single string, or `NULL` when the table has
#'   none (`NULL`, missing, or nothing but spaces).
#' @keywords internal
resolve_typst_caption <- function(caption = NULL) {
  if (is.null(caption)) {
    return(NULL)
  }
  caption <- as.character(caption)
  if (length(caption) != 1) {
    stop("`caption` must be a single string.", call. = FALSE)
  }
  if (is.na(caption) || .typst_is_blank(caption)) {
    return(NULL)
  }
  caption
}

#' Render a data.frame as a raw Typst table, with optional repeating topic values
#'
#' Emits a fenced `{=typst}` block (which Quarto passes through verbatim)
#' containing a `#table(...)` whose column header repeats
#' (`table.header(repeat: true, ...)`) on every page the table continues
#' onto. A rule (`table.hline()`) closes the column header, so it repeats
#' with it under the header on every page, and another ends the table: the
#' rules frame the data. Without `topic_cols`, this is an ordinary
#' repeating-header table.
#'
#' When `topic_cols` is non-empty, the values of those columns are printed
#' once for each group of rows that shares them, and again at the top of
#' each page the group continues onto; `x` must already be sorted by
#' `topic_cols` (`new_tab_tibble()` checks this). A topic column is shown in
#' one of two places, and the `"tabtibble_topic_layout"` attribute of `x`
#' says which, for all the topic columns at once or for each (or leaves it
#' to the table, with `"auto"`; see below):
#'
#' * `"column"` (the default) keeps the topic column as a column, at the
#'   left of the table and left-aligned, as LaTeX's TopicLongTable does. A
#'   value is printed in the first row of its group, and in the first row of
#'   each page (or page column) the group continues onto, and nowhere else.
#'   The repeated value is followed by the continuation mark ("S001
#'   (continued)") where the mark has room; see below. Where Typst has to
#'   narrow a topic column, its values wrap, between words (a topic value
#'   is not hyphenated), and each row of a group is as tall as the group's
#'   wrapped value. A topic value is kept in one piece on one page. The
#'   table is refused, with a Typst compile error that names the table (by
#'   its caption) and the column, when a topic value is taller than a page
#'   has room for, or when a topic column is narrower than the longest word
#'   of its values: give the table more width, shorten the values, or move
#'   topic columns to the heading line. The words are measured as the
#'   table's body shows them, so a rule of the document for the column
#'   header's row (bold, a larger size) does not change whether a column is
#'   wide enough for its values; the `"auto"` layout measures them the same
#'   way. A rule for a body row by its number is not taken into account
#'   beyond the first: the words are measured as the table's first row
#'   under the column header shows them (row 1, or row 2 under a heading
#'   line). So a rule that makes that row's text wider
#'   (`#show table.cell.where(y: 1): set text(size: 14pt)`) can refuse a
#'   table whose values fit, or stop an `"auto"` table, and one for another
#'   row is not checked; style rows by something other than their number,
#'   or put the topic column in the heading line (a topic column takes no
#'   `"tabtibble_widths"` value).
#' * `"header"` puts the topic column in the heading line: one line above
#'   the group's rows with the values of all the topic columns that are in
#'   it, outer to inner, separated by ", " and left-aligned, as a repeating
#'   header row (`table.header(level = 2, ...)`) spanning the table's
#'   columns. These topic columns take no width of their own. A value with
#'   nothing to show is written "(missing)" when it is missing and "(blank)"
#'   when it is empty, as an empty place in a line says nothing (in a
#'   column, an empty cell does). Repeated at the top of a page the group
#'   continues onto, the line ends with the continuation mark, once ("Part:
#'   A, Subject: S001 (continued)"), where the mark has room; see below. A
#'   heading line is never left alone at the bottom of a page -- Typst keeps
#'   a `table.header` row with at least the row after it, verified against a
#'   render long enough to force the break. A heading line is never refused,
#'   and that is its limit: Typst lays it out like any header row, so a word
#'   in it wider than the table runs over the table's edge, and a line so
#'   tall that it leaves no room for a row under it on a page runs off the
#'   page.
#'
#' The continuation mark is "(continued)". The `"tabtibble_topic_continued"`
#' attribute of `x` gives another, as a single string, or `""` for no mark:
#' a repeated value is then the value alone. The mark costs a table nothing:
#' with the mark every row is as tall, and every page holds the same rows,
#' as without it, and no table is refused because of it. (The last point
#' below has the one exception to the rows, in a document with rules for
#' rows by their number.)
#'
#' * A repeat shows the mark only where that adds no line: where the text
#'   with the mark takes no more lines, in the width the text has, than the
#'   text alone. Elsewhere the repeat is the text alone. A topic value with
#'   nothing to show (missing or empty) has no line for a mark, and its
#'   repeat in a column is as empty as it is.
#' * A table with room for its marks gives it to them. Where the table is no
#'   wider than the place it is written in also when each topic column is as
#'   wide as its widest marked value, and each heading line has the width of
#'   its marked text, the columns get those widths, on every page, and every
#'   repeat has its mark. A table that would have to narrow a column for
#'   that is laid out as it is without a mark. So is a table that gives a
#'   column a share of its width (a `"tabtibble_widths"` value such as
#'   `"40%"` or `"2fr"`), in which a mark is shown where it happens to fit.
#'   The room is given to all of a table's marks or to none.
#' * Whether a table has that room is judged with the column header in its
#'   row, with every heading line in the row of the first one, and with
#'   every other cell in the first row under the column header. So a rule of
#'   the document for the column header's row (`#show
#'   table.cell.where(y: 0): strong`) is taken as it applies, and a rule for
#'   a row further down by the row's number (every other row, or the last
#'   one) is not. That is the limit of the judgment, and what it costs
#'   depends on what such a rule does to the width of a cell. Where the
#'   cells are narrower in their rows than they would be in the first one,
#'   a table with room can go without asking for it, and repeats are shown
#'   without their mark. Where they are wider, a table can ask for room it
#'   has not: Typst then narrows its columns as it does those of any table
#'   wider than its place, and a cell can wrap that does not without the
#'   mark. Nothing is refused or runs out of the table in either case;
#'   `"tabtibble_topic_continued"` of `""` keeps the layout from depending
#'   on it.
#'
#' Topic columns and the mark cost compile time, and how much depends on
#' the Typst version, the machine and the table. Of a long listing, a table
#' with its topic columns as columns has been measured at one and a half to
#' three times the compile time of the same cells in a plain table, and
#' with the default mark at two to three times: about 1.6 and 2.2 times
#' under Typst 0.15.1, and from 1.7 and 2.1 to 2.8 and 3.1 times under
#' Typst 0.14.2. The mark's part is that a table that asks for room is
#' measured once more in each of the passes in which Typst lays a document
#' out. With every topic column in the heading line the table takes about
#' as long as a plain table, and with the mark one and a half to two times
#' as long, under either version. A short table differs less.
#' `"tabtibble_topic_continued"` of `""` avoids the mark's part.
#'
#' The three forms this gives:
#'
#' * every topic column a column: `"column"`, or no attribute;
#' * every topic column in the heading line: `"header"`. The table then
#'   needs at least one column that is not a topic column;
#' * the outermost topic columns in the heading line and the others as
#'   columns, for a table too wide to give every topic column a column: one
#'   value for each topic column, in their order or named by them, such as
#'   `c("header", "column")` or `c(Part = "header", Subject = "column")`.
#'   Only the outermost topic columns can be in the heading line (the
#'   `"header"` values come first); anything else is an error. Under each
#'   new heading line the columns' groups start again, and on a page the
#'   table continues onto both the heading line and the columns' values are
#'   repeated, each with the mark where it has room.
#'
#' A table with topic columns shown as columns finds the rows that start a
#' page from where its rows were laid out. For that it writes one element of
#' metadata for each of its rows, which shows nothing: it has the label
#' `<tabtibble-topic-row>`, and as its value a dictionary of the `table` it
#' is of (the location the table is written at) and the number of its
#' `row`. So a document's own `query(metadata)` finds one such element for
#' each row of each of these tables among its own metadata. A table reads
#' only the elements of its own rows: a table in a page header, a table in
#' a cell of another, the same table printed twice, and other metadata with
#' that label do not change what it repeats.
#'
#' A heading line repeated at the top of a page finds out that it is a
#' repeat from a Typst state (`"tabtibble-topic-line-shown"`), which holds
#' for each table being laid out the group of its line laid out last; a
#' table is named there as its rows' markers name it, and removes its entry
#' after its last row. So the heading lines of another table laid out in
#' between, such as a table with heading lines in the page header or
#' footer, do not change which of a table's lines have the mark.
#'
#' Two places a table with topic columns can be written in have limits of
#' their own:
#'
#' * In a cell of another table's column of automatic width, a table's
#'   repeats have no mark: the cell has no width of its own for the table to
#'   ask room for its marks in, so the table asks for none (see above).
#' * In the page footer, a table with a topic column shown as a column is
#'   refused as having a value too tall for the page: the room for a value
#'   is measured from where its cell is down to the page's bottom margin,
#'   and the footer lies below that margin. Put the topic columns of a table
#'   in the footer in the heading line (`"header"`).
#'
#' `"auto"`, for all the topic columns of a table at once, leaves the choice
#' among those forms to the table, when it is compiled. Every topic column
#' is a column where the table can be laid out that way; otherwise the
#' outermost topic column is in the heading line, then the next one too,
#' until the table can be laid out or every topic column is in the line. So
#' an `"auto"` table is never refused for a topic column: not for one
#' narrower than a word of its values, and not for a value taller than the
#' page. It is the table that the layout of the form it took gives, with
#' the same mark, labels and widths.
#'
#' * The form is found from the widths Typst gives the table's columns in
#'   the place the table is written in, so the same table can take another
#'   form on a wider page, and each table of a document finds its own.
#' * Where a form has heading lines, it is tried with its tallest line and
#'   its tallest value together, whichever groups they belong to. So a
#'   table can have one topic column more in the heading line than it
#'   strictly needed, and never one fewer.
#' * A table whose every column is a topic column keeps the innermost one
#'   a column, and can still be refused for it. A table with a raw column
#'   whose cells are `table.cell`s of their own cannot be read cell by
#'   cell, and puts every topic column in the heading line.
#' * The heading line's own limit, above, remains.
#' * `"auto"` for some topic columns with another layout for others is an
#'   error.
#' * Finding the form costs compile time: a long listing takes about a
#'   fifth longer with `"auto"` than with the layout it ends in, and about
#'   a third longer where two forms had to be tried first (measured under
#'   Typst 0.14.2 and 0.15.1).
#'
#' Every table with topic columns says which form it has in one element of
#' metadata, which shows nothing and which a program can ask for
#' (`query(<tabtibble-topic-form>)` in Typst): a dictionary of the table's
#' `caption` (`none` without one), the layout `asked` for, and the names of
#' the topic columns in the `heading` line and of those shown as `columns`.
#' The table's label is not in it: the table is not given its label (Quarto
#' writes the label, with the figure around the table), so two tables with
#' the same caption, or without one, are told apart by their order in the
#' document.
#'
#' Other attributes of `x` adjust the table. Those for columns are for the
#' data columns (the columns not in `topic_cols`):
#'
#' * `"tabtibble_align"`: the column alignment; see `resolve_typst_align()`.
#' * `"tabtibble_widths"`: the column widths; see `resolve_typst_widths()`.
#' * `"tabtibble_header_cols"`: the number of leading data columns that
#'   label their rows; a vertical rule (`table.vline()`) separates them from
#'   the other columns.
#' * `"tabtibble_topic_labels"`: `TRUE` for the heading line to show each
#'   topic value as "<column name>: <value>" instead of the value alone, so
#'   the line says what it is ("Part: A, Subject: S001" rather than
#'   "A, S001"). A topic column shown as a column is named in the column
#'   header and does not read it.
#' * `"tabtibble_typst_raw"`: the names of data columns whose cells are
#'   already Typst markup (for example `$r^2$`); they are written as given,
#'   not escaped, so the caller escapes any literal text in them. The other
#'   backends do not read these attributes, so under them (and under the
#'   markdown fallback outside Quarto) a raw column is escaped like any
#'   other and its markup shows literally.
#'
#' Cell text is escaped (see `escape_typst()`), so a cell shows the
#' characters of its text, and column names, in the column header and in
#' the heading line, are escaped like cell text. A number is the exception:
#' in a cell of a numeric column (`is.numeric()`, the columns that are
#' right-aligned by default), the `-` of the number's sign and of its
#' exponent is written as the minus sign, U+2212. That goes by the column's
#' type, not by how a text reads: the `-` of a column of text, of a factor,
#' of a date or a date-time, of a column name and of the continuation mark
#' stays a hyphen-minus. A numeric topic column is a numeric column, and
#' its values have the minus sign in their column and in the heading line.
#'
#' @param x A data.frame.
#' @param topic_cols Character vector of column names (outer to inner) whose
#'   values group the rows and repeat on each page, or `character(0)` (the
#'   default) for an ordinary table.
#' @param caption The table's caption, or `NULL`. It is not written with
#'   the table (Quarto's crossref wrapper has it); it names the table in the
#'   compile errors that refuse it.
#' @param ... Unused; present for interface consistency with the other
#'   backends.
#' @returns `NULL`, invisibly; called for the side effect of writing the
#'   rendered table with `cat()`.
#' @keywords internal
render_typst_table <- function(x, topic_cols = character(0), caption = NULL, ...) {
  parts <- .typst_table_parts(x, topic_cols, caption)
  cat("```{=typst}\n")
  cat(c(parts$defs, parts$call, "```"), sep = "\n")
  invisible(NULL)
}

# The Typst source of a table, in two parts, and what a page wrapper needs to
# know of it (see `.typst_page_member()`).
#
# @inheritParams render_typst_table
# @returns A list of `defs`, the top-level definitions written before the
#   table (`#let` lines; none for a table without topic columns); `call`, the
#   source that writes the table (the `#table(` of a plain table, or the call
#   of a table with topic columns); and `member`, the facts a page wrapper
#   builds the table's member from: `n_topic`, the forms the table can take
#   (`first` and `last`), `auto`, `asked` (the layout asked for), `rows`,
#   `marked_lines`, `asks`, `caption`, the column names (`topic_cols`,
#   `data_cols`) and the words of each data column (`data_words`).
# @keywords internal
.typst_table_parts <- function(x, topic_cols = character(0), caption = NULL) {
  caption <- resolve_typst_caption(caption)
  raw_cols <- attr(x, "tabtibble_typst_raw", exact = TRUE)
  if (is.null(raw_cols)) {
    raw_cols <- character(0)
  }
  topic_labels <- resolve_typst_topic_labels(attr(x, "tabtibble_topic_labels", exact = TRUE))
  topic_layout <- resolve_typst_topic_layout(attr(x, "tabtibble_topic_layout", exact = TRUE), topic_cols)
  topic_continued <- resolve_typst_topic_continued(attr(x, "tabtibble_topic_continued", exact = TRUE))
  n_topic <- length(topic_cols)
  # The form of the table: how many of its outermost topic columns are in
  # the heading line. The others are columns, before the data columns. With
  # "auto" the form is found where the table is written.
  auto <- n_topic > 0 && all(topic_layout == "auto")
  form <- sum(topic_layout == "header")
  data_cols <- setdiff(names(x), topic_cols)
  n_data <- length(data_cols)
  if (form > 0 && n_topic - form + n_data == 0) {
    stop(
      "`tabtibble_topic_layout = \"header\"` needs at least one column that is not a topic column.",
      call. = FALSE
    )
  }
  bad_raw <- setdiff(raw_cols, data_cols)
  if (length(bad_raw) > 0) {
    stop(
      sprintf("`tabtibble_typst_raw` names column(s) that are not data columns: %s", paste(sQuote(bad_raw), collapse = ", ")),
      call. = FALSE
    )
  }
  align <- resolve_typst_align(x[data_cols], attr(x, "tabtibble_align", exact = TRUE))
  widths <- attr(x, "tabtibble_widths", exact = TRUE)
  header_cols <- resolve_typst_header_cols(x[data_cols], attr(x, "tabtibble_header_cols", exact = TRUE))
  heads <- vapply(escape_typst(data_cols), .typst_header_cell, character(1))
  topic_heads <- vapply(escape_typst(topic_cols), .typst_header_cell, character(1))
  n_row <- nrow(x)
  # Each row's data cells.
  cells <- lapply(seq_len(n_row), function(i) {
    vapply(data_cols, function(cn) .typst_cell(.typst_column_text(x[[cn]][i], cn %in% raw_cols)), character(1))
  })

  # The words of each column that is not a topic column, and of the header of
  # every column: what a page wrapper checks a column's width against (see
  # `.typst_page_member()`). A raw column's cells are markup, which has no
  # words to cut out of the text, so only its header's words are checked.
  data_words <- vapply(
    data_cols,
    function(cn) .typst_topic_words(if (!(cn %in% raw_cols)) .typst_column_text(x[[cn]]) else character(0)),
    character(1),
    USE.NAMES = FALSE
  )
  member <- list(
    n_topic = n_topic, first = form, last = form, auto = auto, asked = topic_layout, rows = n_row,
    marked_lines = FALSE, asks = FALSE, caption = caption, topic_cols = topic_cols, data_cols = data_cols,
    data_words = data_words, head_words = .typst_header_words(c(topic_cols, data_cols)),
    line_words = rep("()", n_topic)
  )
  if (n_topic == 0 || n_row == 0) {
    # No group to show: a table as Typst has it, with the topic columns that
    # are not in a heading line in its column header.
    lead <- seq_len(n_topic)[topic_layout != "header"]
    call <- c(
      "#table(",
      sprintf("  columns: %s,", resolve_typst_widths(x[data_cols], widths, n_lead = length(lead))),
      sprintf("  align: %s,", .typst_array(c(rep("left", length(lead)), align))),
      if (header_cols > 0) sprintf("  table.vline(x: %d),", length(lead) + header_cols),
      sprintf("  table.header(repeat: true, %s, table.hline(),),", paste(c(topic_heads[lead], heads), collapse = ", ")),
      sprintf("  %s,", vapply(cells, paste, character(1), collapse = ", ")),
      "  table.hline(),",
      ")"
    )
    # Its columns as written: the topic columns not in a heading line, then
    # the data columns, each with its words.
    member$topic_cols <- character(0)
    member$data_cols <- c(topic_cols[lead], data_cols)
    member$data_words <- c(
      vapply(topic_cols[lead], function(cn) .typst_topic_words(.typst_column_text(x[[cn]])), character(1), USE.NAMES = FALSE),
      data_words
    )
    member$head_words <- .typst_header_words(member$data_cols)
    member$line_words <- character(0)
    member$n_topic <- 0L
    member$first <- 0L
    member$last <- 0L
    member$auto <- FALSE
    return(list(defs = character(0), call = call, member = member))
  }

  changes <- topic_group_changes(x, topic_cols)
  topic_text <- lapply(x[topic_cols], .typst_column_text)
  distinct <- lapply(topic_cols, function(cn) .typst_topic_distinct(topic_text[[cn]], is.na(x[[cn]])))
  # The forms the table can have, by which topic columns can be a column and
  # which can be in the heading line: the one its layout says, or with
  # "auto" every one from all of them as columns to all of them in the
  # line. A table has to keep a column, so one whose every column is a topic
  # column keeps the innermost.
  last <- if (auto) n_topic - (n_data == 0) else form
  can_column <- seq_len(n_topic) > if (auto) 0L else form
  can_line <- seq_len(n_topic) <= last
  marked_lines <- last > 0 && nzchar(topic_continued)
  # The values a topic column shown as a column can repeat with the mark.
  repeat_values <- lapply(seq_len(n_topic), function(lvl) {
    if (!can_column[[lvl]] || !nzchar(topic_continued)) {
      return(character(0))
    }
    .typst_topic_repeat_values(topic_text[[lvl]], changes[, lvl])
  })
  # A table asks for room for its marks (see `.typst_topic_call()`) when it
  # has a marked line or a value to mark, and when the width of each of its
  # columns is its content's or a length: a share of the table's width
  # ("40%", "2fr") is no width in the layout without bounds that the asking
  # is decided from.
  asks <- (marked_lines || any(lengths(repeat_values) > 0)) && !any(grepl("(%|fr)$", widths))

  # A topic column's words and its values as a cell shows them, where it
  # can be a column; its values as a heading line shows them, where it can
  # be in the line.
  words <- vapply(
    seq_len(n_topic),
    function(lvl) if (can_column[[lvl]]) .typst_topic_words(topic_text[[lvl]]) else "()",
    character(1)
  )
  repeats <- vapply(repeat_values, function(values) .typst_content_array(if (asks) values else character(0)), character(1))
  values <- vapply(
    seq_len(n_topic),
    function(lvl) .typst_array(if (can_column[[lvl]]) .typst_cell(distinct[[lvl]]$text) else character(0)),
    character(1)
  )
  pieces <- vapply(
    seq_len(n_topic),
    function(lvl) {
      if (!can_line[[lvl]]) {
        return("()")
      }
      .typst_array(.typst_cell(
        .typst_topic_pieces(escape_typst(topic_cols[[lvl]]), distinct[[lvl]]$text, topic_labels, distinct[[lvl]]$missing)
      ))
    },
    character(1)
  )
  # The outermost topic column whose group each row starts, if any.
  start <- apply(changes, 1, function(starts) match(TRUE, starts, nomatch = n_topic + 1L))
  index <- matrix(vapply(distinct, function(column) column$index, integer(n_row)), nrow = n_row)
  # The data columns' widths, as Typst tracks: their own, or automatic.
  tracks <- resolve_typst_widths(x[data_cols], widths)
  if (is.null(widths)) {
    tracks <- sprintf("(auto,) * %s", tracks)
  }
  # What every table with topic columns has; the Typst functions of what
  # its forms have (topic columns shown as columns, heading lines with a
  # mark, a width to measure); its data and the function that builds it;
  # the functions that find its form, which build it to try one; and its
  # call.
  defs <- c(
    .typst_topic_shared_defs(topic_continued, topic_cols),
    if (any(can_column)) .typst_topic_column_defs(words, repeats, caption),
    if (marked_lines) .typst_topic_line_defs(),
    if (asks || auto) .typst_topic_width_defs(),
    .typst_topic_data(topic_heads, values, pieces, start, index, vapply(cells, .typst_array, character(1))),
    .typst_topic_builder(n_topic, tracks, align, header_cols, heads),
    if (auto) .typst_topic_auto_defs(n_topic, last)
  )
  call <- if (auto) {
    .typst_topic_auto_call(marked_lines, asks, n_row, caption)
  } else {
    .typst_topic_call(form, n_topic, marked_lines, asks, n_row, topic_layout, caption)
  }
  # The words of each topic column's values as a heading line shows them.
  member$line_words <- vapply(
    seq_len(n_topic),
    function(lvl) {
      if (!can_line[[lvl]]) {
        return("()")
      }
      .typst_strong_word_array(
        .typst_topic_pieces(escape_typst(topic_cols[[lvl]]), distinct[[lvl]]$text, topic_labels, distinct[[lvl]]$missing)
      )
    },
    character(1)
  )
  member$first <- if (auto) 0L else form
  member$last <- last
  member$marked_lines <- marked_lines
  member$asks <- asks
  list(defs = defs, call = call, member = member)
}

# The Typst rules for the figures Quarto writes a table in
# (`kind: "quarto-float-tbl"`, caption at the top):
#
# * A long table must be allowed to break across pages: Typst's `figure` is
#   non-breakable by default (verified against Typst 0.14.2 -- without this,
#   a table taller than one page overlaps itself rather than continuing onto
#   the next page).
# * The caption stays on the page of the table's first rows: a caption is
#   laid out as a block, and a sticky block is moved to the next page with
#   what follows it rather than left alone at the foot of a page. Both are
#   show-set rules, so they can be written before every table: a show rule
#   with a function, repeated, nests, and some 40 tables exceed Typst's
#   maximum show rule depth.
#
# @returns A character vector of Typst source lines, named `breakable` and
#   `caption_sticky`.
# @keywords internal
.typst_figure_rules <- function() {
  c(
    breakable = "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)",
    caption_sticky = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: top): set block(sticky: true)"
  )
}

# The rules of `.typst_figure_rules()` must be emitted as their own top-level
# `{=typst}` block *before* the table's `::: {#tbl-<label>}` div, not inside
# it: a `#show` rule placed inside the div ends up nested inside Quarto's own
# `#figure(...)` call for that div (its content becomes the figure's body
# argument), too late to affect that figure itself.
emit_typst_figure_rules <- function() {
  cat("```{=typst}\n", paste(unname(.typst_figure_rules()), collapse = "\n"), "\n```\n\n", sep = "")
  invisible(NULL)
}
