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
#   made once (`.typst_topic_table()`): where the table with room for every
#   mark is no wider than the place it is written in, a topic column asks
#   for the width of its widest marked value and a heading line for that of
#   its marked text, each with a block of that width and no height
#   (`tabtibble-topic-claim`, `tabtibble-topic-line-claim`). A table that
#   would have to narrow a column for it asks for nothing, and is then laid
#   out exactly as it is without a mark.
#
# Neither step reads where anything was laid out, so neither can keep the
# layout from converging (see `.typst_topic_column_defs()`).

# The definition of the continuation mark and of the test for showing it,
# which the functions of the topic columns and of the heading line both use.
#
# @param continued The escaped continuation mark, or `""` for none. It
#   follows a repeated value after a space.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_continued_defs <- function(continued) {
  c(
    sprintf("#let tabtibble-topic-continued = [%s]", if (nzchar(continued)) paste0(" ", continued) else ""),
    "#let tabtibble-topic-room(width, body, mark) = (",
    "  measure(width: width, body + mark).height <= measure(width: width, body).height + 0.01pt",
    ")"
  )
}

# The Typst functions that give the width a table has when nothing narrows
# it, written before each table that asks for room for its marks (see
# `.typst_topic_table()`).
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
# group, and a state holds the number of the line laid out last: a line that
# finds its own number there is a repeat (`tabtibble-topic-line`). The state
# is cleared before the table, so that a table's first line is never taken
# for a repeat of a line of the table before it.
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
    "#let tabtibble-topic-line-shown = state(\"tabtibble-topic-line-shown\", none)",
    "#let tabtibble-topic-line-claim(group, body) = stack(body, context block(",
    "  width: measure(body + strong(tabtibble-topic-continued)).width,",
    "  height: 0pt,",
    "))",
    "#let tabtibble-topic-line(group, body, claim: false) = {",
    "  context if tabtibble-topic-line-shown.get() == group {",
    "    place(top + left, layout(size => if tabtibble-topic-room(size.width, body, strong(tabtibble-topic-continued)) {",
    "      pdf.artifact(hide(body) + strong(tabtibble-topic-continued))",
    "    }))",
    "  }",
    "  tabtibble-topic-line-shown.update(group)",
    "  if claim { tabtibble-topic-line-claim(group, body) } else { body }",
    "}",
    "#tabtibble-topic-line-shown.update(none)"
  )
}

# The Typst functions behind the "column" topic layout, written before each
# table that uses it.
#
# Which rows start a page (or a page column) is worked out once for the
# whole table, and the cells are told: each row has one marker, in its first
# topic cell (`tabtibble-topic-row`, metadata that shows nothing), and the
# `context` the table is written in (see `.typst_topic_table()`) asks where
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
#   (`tabtibble-topic-head`, in the column's header cell, checks the words;
#   a word is what stands between spaces, and a topic cell does not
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
# @param continued The escaped continuation mark, or `""` for none. It
#   follows a repeated value.
# @param topic_cols The names of the topic columns shown as columns, for
#   the error messages.
# @param words The words each column's values need room for, one string of
#   Typst source per column (see `.typst_topic_words()`).
# @param repeats The values of each column that a table with room gives
#   the width of, with the mark: those of the cells that can show a repeat,
#   one Typst array of content per column (see `.typst_content_array()`),
#   an empty one for a column that asks for nothing.
# @param caption The table's caption, for the error messages, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_column_defs <- function(continued, topic_cols, words, repeats, caption = NULL) {
  where <- if (is.null(caption)) "" else paste0("in the table \"", caption, "\", ")
  c(
    .typst_topic_continued_defs(continued),
    sprintf("#let tabtibble-topic-where = %s", .typst_string(where)),
    sprintf("#let tabtibble-topic-names = (%s)", paste0(.typst_string(topic_cols), ",", collapse = " ")),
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
    "#let tabtibble-topic-plain(..cell) = cell.pos().last()",
    "#let tabtibble-topic-claim(level, body) = stack(body, context block(",
    "  width: measure(stack(..tabtibble-topic-repeats.at(level - 1).map(value => value + tabtibble-topic-continued))).width,",
    "  height: 0pt,",
    "))",
    "#let tabtibble-topic-head(level, body, claim: false) = {",
    "  place(top + left, layout(size => {",
    "    let needed = measure(stack(..tabtibble-topic-words.at(level - 1))).width",
    "    assert(needed <= size.width + 0.01pt, message: \"tabtibble: \" + tabtibble-topic-where + \"the topic column \"",
    "      + repr(tabtibble-topic-names.at(level - 1)) + \" is narrower than the longest word of its values, which needs \"",
    "      + repr(needed) + \" \" + if size.width > 0pt { \"of \" + repr(size.width) } else {",
    "        \"where the other columns already take the table's whole width\"",
    "      } + \". Shorten it, give the table more width, or put topic columns in the heading line (the table's\"",
    "      + \" tabtibble_topic_layout attribute).\")",
    "  }))",
    "  if claim { tabtibble-topic-claim(level, body) } else { body }",
    "}",
    "#let tabtibble-topic-first(id, row, level, body) = block(breakable: false, {",
    "  set text(hyphenate: false)",
    "  tabtibble-topic-fits(level, body)",
    "  if level == 1 { tabtibble-topic-row(id, row) }",
    "  body",
    "})",
    "#let tabtibble-topic-more(id, starts, row, level, body) = block(breakable: false, {",
    "  set text(hyphenate: false)",
    "  if starts.at(row - 1, default: false) {",
    "    place(top + left, pdf.artifact(layout(size => {",
    "      body",
    "      if tabtibble-topic-room(size.width, body, tabtibble-topic-continued) { tabtibble-topic-continued }",
    "    })))",
    "    tabtibble-topic-fits(level, body)",
    "  }",
    "  if level == 1 { tabtibble-topic-row(id, row) }",
    "  hide(body)",
    "})"
  )
}

# The Typst source around a table that has to be told something before it
# is written: which of its rows start a page, and whether it has room for
# its marks. Such a table is written as a function of the topic functions
# that depend on the answer; its parameters have the names of the functions
# they stand for, so a table's rows are written the same either way.
#
# * A table with topic columns is called in a `context`. Its location is
#   the table's name (`id`), which every topic cell is given for its row's
#   marker, and it is where the rows that start a page are found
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
# @param topic_cells Whether the table has topic columns shown as columns.
# @param marked_lines Whether the table has a heading line with a mark.
# @param asks Whether the table asks for room for its marks.
# @param rows The number of rows of the table.
# @returns A list of two character vectors of Typst source lines: `open`,
#   the line that opens the table, and `close`, which follows the table's
#   `)`.
# @keywords internal
.typst_topic_table <- function(topic_cells, marked_lines, asks, rows) {
  if (!topic_cells && !asks) {
    return(list(open = "#table(", close = character(0)))
  }
  parts <- rbind(
    data.frame(
      name = "tabtibble-topic-first", measured = "tabtibble-topic-plain", written = "tabtibble-topic-first.with(id)",
      cells = TRUE, told = TRUE
    ),
    data.frame(
      name = "tabtibble-topic-more", measured = "tabtibble-topic-plain", written = "tabtibble-topic-more.with(id, starts)",
      cells = TRUE, told = TRUE
    ),
    data.frame(
      name = "tabtibble-topic-head", measured = "tabtibble-topic-claim", written = "tabtibble-topic-head.with(claim: claim)",
      cells = TRUE, told = FALSE
    ),
    data.frame(
      name = "tabtibble-topic-line", measured = "tabtibble-topic-line-claim",
      written = "tabtibble-topic-line.with(claim: claim)", cells = FALSE, told = FALSE
    )
  )
  # A table that does not ask is a function only of the cells that are told
  # the table's name and which rows start a page.
  parts <- parts[(asks | parts$told) & ((parts$cells & topic_cells) | (!parts$cells & marked_lines)), ]
  call <- c(
    if (asks) {
      c(
        "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
        paste0("    ", parts$measured, ","),
        "  )) + 0.01pt <= size.width"
      )
    },
    if (topic_cells) c("  let id = here()", sprintf("  let starts = tabtibble-topic-starts(id, %d)", rows)),
    "  tabtibble-topic-table(",
    paste0("    ", parts$written, ","),
    "  )"
  )
  around <- if (!asks) {
    c("#context {", "}")
  } else if (topic_cells) {
    c("#layout(size => context {", "})")
  } else {
    c("#layout(size => {", "})")
  }
  list(
    open = sprintf("#let tabtibble-topic-table(%s) = table(", paste(parts$name, collapse = ", ")),
    close = c(around[[1]], call, around[[2]])
  )
}

# One row's topic cells in the "column" layout.
#
# @param values The row's escaped topic values, outer to inner.
# @param starts Whether the row starts a group at each topic level (a row of
#   `topic_group_changes()`).
# @param row The number of the row in its table, which a topic cell is
#   written with: for its row's marker, and to be told whether its row
#   starts a page.
# @returns A character vector of Typst cells, one per topic column.
# @keywords internal
.typst_topic_column_cells <- function(values, starts, row) {
  level <- seq_along(values)
  cells <- sprintf("tabtibble-topic-first(%d, %d)[%s]", row, level, values)
  cells[!starts] <- sprintf("tabtibble-topic-more(%d, %d)[%s]", row, level[!starts], values[!starts])
  cells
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
# `tabtibble-topic-head` measures to see that a topic column is wide enough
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

# The text of a topic heading line: the topic values, outer to inner.
#
# A value with nothing to show is written as "(missing)" when it is
# missing and as "(blank)" when it is empty or only spaces. In a column, an
# empty cell under the column's name says that; in a line, an empty place
# between commas does not, and a line with nothing in it is not valid Typst
# strong text. The two differ so that a missing and an empty value, which
# are two groups, do not make two lines that read the same.
#
# @param names The escaped names of the topic columns in the line.
# @param values Their escaped values for the group.
# @param labels Whether each value is preceded by its column's name.
# @param missing Whether each value is missing.
# @returns A single string of Typst markup.
# @keywords internal
.typst_topic_line <- function(names, values, labels, missing = rep(FALSE, length(values))) {
  values[.typst_is_blank(values)] <- "(blank)"
  values[missing] <- "(missing)"
  if (labels) {
    values <- paste0(names, ": ", values)
  }
  paste(values, collapse = ", ")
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
#'   topic column or in their order. The `"header"` columns must be the
#'   outermost ones; see `render_typst_table()`.
#' @param topic_cols The topic columns, outer to inner.
#' @returns A character vector of `"column"` and `"header"`, one for each
#'   topic column, the `"header"` values first.
#' @keywords internal
resolve_typst_topic_layout <- function(topic_layout = NULL, topic_cols = character(0)) {
  n_topic <- length(topic_cols)
  if (is.null(topic_layout)) {
    return(rep("column", n_topic))
  }
  ok <- is.character(topic_layout) && length(topic_layout) > 0 && !anyNA(topic_layout) &&
    all(topic_layout %in% c("column", "header"))
  if (!ok) {
    stop(
      "`tabtibble_topic_layout` must be \"column\" or \"header\", once for all the topic columns or once for each.",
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
#' says which, for all the topic columns at once or for each:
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
#'   topic columns to the heading line.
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
#'   one) is not. That is the limit of the judgement, and what it costs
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
  caption <- resolve_typst_caption(caption)
  raw_cols <- attr(x, "tabtibble_typst_raw", exact = TRUE)
  if (is.null(raw_cols)) {
    raw_cols <- character(0)
  }
  topic_labels <- resolve_typst_topic_labels(attr(x, "tabtibble_topic_labels", exact = TRUE))
  topic_layout <- resolve_typst_topic_layout(attr(x, "tabtibble_topic_layout", exact = TRUE), topic_cols)
  topic_continued <- resolve_typst_topic_continued(attr(x, "tabtibble_topic_continued", exact = TRUE))
  n_topic <- length(topic_cols)
  # The topic columns written in the heading line, and those written as
  # columns before the data columns.
  line_cols <- topic_cols[topic_layout == "header"]
  lead_cols <- topic_cols[topic_layout == "column"]
  n_line <- length(line_cols)
  n_lead <- length(lead_cols)
  data_cols <- setdiff(names(x), topic_cols)
  if (n_line > 0 && n_lead + length(data_cols) == 0) {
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
  n_col <- length(data_cols)
  align <- c(rep("left", n_lead), resolve_typst_align(x[data_cols], attr(x, "tabtibble_align", exact = TRUE)))
  columns <- resolve_typst_widths(x[data_cols], attr(x, "tabtibble_widths", exact = TRUE), n_lead = n_lead)
  header_cols <- resolve_typst_header_cols(x[data_cols], attr(x, "tabtibble_header_cols", exact = TRUE))
  topic_names <- escape_typst(topic_cols)
  n_row <- nrow(x)
  if (n_row > 0 && n_topic > 0) {
    changes <- topic_group_changes(x, topic_cols)
    topic_values <- lapply(x[topic_cols], .typst_column_text)
  }
  header_cells <- vapply(escape_typst(c(lead_cols, data_cols)), .typst_header_cell, character(1))
  line <- seq_len(n_line)
  lead <- n_line + seq_len(n_lead)

  # The Typst functions of the topic columns are written only where there is
  # a topic cell to call them, and those of the heading line only where
  # there is a heading line and a mark for its repeats.
  topic_cells <- n_row > 0 && n_lead > 0
  marked_lines <- n_row > 0 && n_line > 0 && nzchar(topic_continued)
  repeat_values <- if (topic_cells && nzchar(topic_continued)) {
    lapply(lead, function(lvl) .typst_topic_repeat_values(topic_values[[lvl]], changes[, lvl]))
  } else {
    list()
  }
  # A table asks for room for its marks (see `.typst_topic_table()`) when it
  # has a marked line or a value to mark, and when the width of each of its
  # columns is its content's or a length: a share of the table's width
  # ("40%", "2fr") is no width in the layout without bounds that the asking
  # is decided from.
  claims <- (marked_lines || any(lengths(repeat_values) > 0)) &&
    !any(grepl("(%|fr)$", attr(x, "tabtibble_widths", exact = TRUE)))

  cat("```{=typst}\n")
  if (topic_cells) {
    words <- vapply(lead, function(lvl) .typst_topic_words(topic_values[[lvl]]), character(1))
    repeats <- if (claims) vapply(repeat_values, .typst_content_array, character(1)) else rep("()", n_lead)
    cat(.typst_topic_column_defs(topic_continued, lead_cols, words, repeats, caption), sep = "\n")
    header_cells[seq_len(n_lead)] <- sprintf("tabtibble-topic-head(%d)%s", seq_len(n_lead), header_cells[seq_len(n_lead)])
  }
  if (marked_lines) {
    if (!topic_cells) {
      cat(.typst_topic_continued_defs(topic_continued), sep = "\n")
    }
    cat(.typst_topic_line_defs(), sep = "\n")
    # The number of each row's heading-line group.
    line_group <- cumsum(changes[, n_line])
  }
  if (claims) {
    cat(.typst_topic_width_defs(), sep = "\n")
  }
  around <- .typst_topic_table(topic_cells, marked_lines, claims, n_row)
  cat(around$open, "\n", sep = "")
  cat("  columns: ", columns, ",\n", sep = "")
  cat("  align: (", paste(align, collapse = ", "), ",),\n", sep = "")
  if (header_cols > 0) {
    cat("  table.vline(x: ", n_lead + header_cols, "),\n", sep = "")
  }
  cat("  table.header(repeat: true, ", paste(header_cells, collapse = ", "), ", table.hline(),),\n", sep = "")

  for (i in seq_len(n_row)) {
    cells <- vapply(data_cols, function(cn) .typst_cell(.typst_column_text(x[[cn]][i], cn %in% raw_cols)), character(1))
    if (n_topic > 0) {
      values <- vapply(topic_values, function(column) column[[i]], character(1))
      # The innermost level of the heading line starts a group whenever any
      # level of it does.
      if (n_line > 0 && changes[i, n_line]) {
        # `align: left` because a spanning cell otherwise takes the
        # alignment of the first column it covers (right, for a numeric
        # column).
        missing <- vapply(topic_cols[line], function(cn) is.na(x[[cn]][i]), logical(1))
        text <- paste0("[*", .typst_topic_line(topic_names[line], values[line], topic_labels, missing), "*]")
        cat(
          "  table.header(level: 2, table.cell(colspan: ", n_lead + n_col, ", align: left",
          if (marked_lines) sprintf(", tabtibble-topic-line(%d)%s)", line_group[[i]], text) else paste0(")", text),
          "),\n",
          sep = ""
        )
      }
      cells <- c(.typst_topic_column_cells(values[lead], changes[i, lead], i), cells)
    }
    cat("  ", paste(cells, collapse = ", "), ",\n", sep = "")
  }
  cat("  table.hline(),\n")
  cat(c(")", around$close, "```"), sep = "\n")
  invisible(NULL)
}

# Long raw-Typst tables must be allowed to break across pages: Typst's
# `figure` is non-breakable by default (verified against Typst 0.14.2 --
# without this, a table taller than one page overlaps itself rather than
# continuing onto the next page). This must be emitted as its own top-level
# `{=typst}` block *before* the table's `::: {#tbl-<label>}` div, not
# inside it: a `#show` rule placed inside the div ends up nested inside
# Quarto's own `#figure(...)` call for that div (its content becomes the
# figure's body argument), too late to affect whether that figure itself is
# breakable.
emit_typst_breakable_figure_rule <- function() {
  cat("```{=typst}\n#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)\n```\n\n")
  invisible(NULL)
}
