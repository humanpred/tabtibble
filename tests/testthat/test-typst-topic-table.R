# The table part of the source render_typst_table() wrote: from the line
# that opens the table on (`#table(`, or the table as a function of its
# topic functions), without the Typst functions written before it.
table_source <- function(out) {
  out[seq(which(out == "#table(" | startsWith(out, "#let tabtibble-topic-table(")), length(out))]
}

test_that("the Typst functions of the column topic layout are exactly these", {
  expect_identical(
    .typst_topic_column_defs("", c("Part", "Sub\"ject"), c("([P1], [P2],)", "([S1],)"), c("([P1],)", "()")),
    c(
      "#let tabtibble-topic-continued = []",
      "#let tabtibble-topic-room(width, body, mark) = (",
      "  measure(width: width, body + mark).height <= measure(width: width, body).height + 0.01pt",
      ")",
      "#let tabtibble-topic-where = \"\"",
      "#let tabtibble-topic-names = (\"Part\", \"Sub\\\"ject\",)",
      "#let tabtibble-topic-words = (",
      "  ([P1], [P2],),",
      "  ([S1],),",
      ")",
      "#let tabtibble-topic-repeats = (",
      "  ([P1],),",
      "  (),",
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
  )
  # A mark follows the repeated value after a space, and a caption names the
  # table in the messages; nothing else changes.
  with_mark <- .typst_topic_column_defs("(continued)", "Part", "([P1],)", "()", caption = "Listing \"one\"")
  plain <- .typst_topic_column_defs("", "Part", "([P1],)", "()")
  expect_identical(with_mark[c(1, 5)], c(
    "#let tabtibble-topic-continued = [ (continued)]",
    "#let tabtibble-topic-where = \"in the table \\\"Listing \\\"one\\\"\\\", \""
  ))
  expect_identical(plain[c(1, 5)], c("#let tabtibble-topic-continued = []", "#let tabtibble-topic-where = \"\""))
  expect_identical(with_mark[-c(1, 5)], plain[-c(1, 5)])
})

test_that("the mark's definition and the test for showing it are exactly these", {
  expect_identical(
    .typst_topic_continued_defs("(continued)"),
    c(
      "#let tabtibble-topic-continued = [ (continued)]",
      "#let tabtibble-topic-room(width, body, mark) = (",
      "  measure(width: width, body + mark).height <= measure(width: width, body).height + 0.01pt",
      ")"
    )
  )
  expect_identical(.typst_topic_continued_defs("")[[1]], "#let tabtibble-topic-continued = []")
  expect_identical(.typst_topic_continued_defs("")[-1], .typst_topic_continued_defs("(continued)")[-1])
})

test_that("the Typst functions of the heading line's mark are exactly these", {
  expect_identical(
    .typst_topic_line_defs(),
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
  )
})

test_that("the Typst function that measures a table's width from its cells is exactly this", {
  expect_identical(
    .typst_topic_width_defs(),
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
  )
})

test_that("a table is written as a function of the topic functions it has to be told something for", {
  # Topic columns, a heading line, and asking for room: measured with the
  # functions that only ask for the room, then told which rows start a page
  # and written with the real ones.
  expect_identical(
    .typst_topic_table(topic_cells = TRUE, marked_lines = TRUE, asks = TRUE, rows = 12),
    list(
      open = "#let tabtibble-topic-table(tabtibble-topic-first, tabtibble-topic-more, tabtibble-topic-head, tabtibble-topic-line) = table(",
      close = c(
        "#layout(size => context {",
        "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
        "    tabtibble-topic-plain,",
        "    tabtibble-topic-plain,",
        "    tabtibble-topic-claim,",
        "    tabtibble-topic-line-claim,",
        "  )) + 0.01pt <= size.width",
        "  let id = here()",
        "  let starts = tabtibble-topic-starts(id, 12)",
        "  tabtibble-topic-table(",
        "    tabtibble-topic-first.with(id),",
        "    tabtibble-topic-more.with(id, starts),",
        "    tabtibble-topic-head.with(claim: claim),",
        "    tabtibble-topic-line.with(claim: claim),",
        "  )",
        "})"
      )
    )
  )
  # Only the functions the table has are its parameters.
  expect_identical(
    .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = TRUE, rows = 3),
    list(
      open = "#let tabtibble-topic-table(tabtibble-topic-first, tabtibble-topic-more, tabtibble-topic-head) = table(",
      close = c(
        "#layout(size => context {",
        "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
        "    tabtibble-topic-plain,",
        "    tabtibble-topic-plain,",
        "    tabtibble-topic-claim,",
        "  )) + 0.01pt <= size.width",
        "  let id = here()",
        "  let starts = tabtibble-topic-starts(id, 3)",
        "  tabtibble-topic-table(",
        "    tabtibble-topic-first.with(id),",
        "    tabtibble-topic-more.with(id, starts),",
        "    tabtibble-topic-head.with(claim: claim),",
        "  )",
        "})"
      )
    )
  )
  # A heading line alone has no rows to be told about: nothing reads where
  # anything is.
  expect_identical(
    .typst_topic_table(topic_cells = FALSE, marked_lines = TRUE, asks = TRUE, rows = 3),
    list(
      open = "#let tabtibble-topic-table(tabtibble-topic-line) = table(",
      close = c(
        "#layout(size => {",
        "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
        "    tabtibble-topic-line-claim,",
        "  )) + 0.01pt <= size.width",
        "  tabtibble-topic-table(",
        "    tabtibble-topic-line.with(claim: claim),",
        "  )",
        "})"
      )
    )
  )
  # Not asking: a function only of the cells that are told the table's name
  # and which rows start a page, with a marked heading line or without.
  expect_identical(
    .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 7),
    list(
      open = "#let tabtibble-topic-table(tabtibble-topic-first, tabtibble-topic-more) = table(",
      close = c(
        "#context {",
        "  let id = here()",
        "  let starts = tabtibble-topic-starts(id, 7)",
        "  tabtibble-topic-table(",
        "    tabtibble-topic-first.with(id),",
        "    tabtibble-topic-more.with(id, starts),",
        "  )",
        "}"
      )
    )
  )
  expect_identical(
    .typst_topic_table(topic_cells = TRUE, marked_lines = TRUE, asks = FALSE, rows = 7),
    .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 7)
  )
  # Nothing to be told: a plain table.
  for (marked_lines in c(TRUE, FALSE)) {
    expect_identical(
      .typst_topic_table(topic_cells = FALSE, marked_lines = marked_lines, asks = FALSE, rows = 7),
      list(open = "#table(", close = character(0))
    )
  }
})

test_that(".typst_topic_words lists each word once, splitting where Typst can break a line", {
  expect_identical(.typst_topic_words(c("S 1", "S 1", "S2")), "([S], [1], [S2],)")
  expect_identical(.typst_topic_words("(more to\tcome)"), "([(more], [to], [come)],)")
  # A no-break space keeps its words together, as it does in Typst.
  expect_identical(.typst_topic_words("10\u00a0mg fasted"), "([10\u00a0mg], [fasted],)")
  # No words at all (no texts, or only empty ones): an empty array.
  expect_identical(.typst_topic_words(character(0)), "()")
  expect_identical(.typst_topic_words(c("", " ")), "()")
})

test_that(".typst_topic_repeat_values gives the values of the cells that can show a marked repeat", {
  # Of S1 (three rows), S2 (one row) and S3 (two rows), the rows after a
  # group's first hold S1 and S3.
  expect_identical(
    .typst_topic_repeat_values(c("S1", "S1", "S1", "S2", "S3", "S3"), c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE)),
    c("S1", "S3")
  )
  # A value with nothing to show has no line for a mark: empty, spaces, or
  # a no-break space.
  expect_identical(
    .typst_topic_repeat_values(c("", "", " ", " ", "\u00a0", "\u00a0", "x", "x"), rep(c(TRUE, FALSE), 4)),
    "x"
  )
  # No row after a group's first, and no row at all.
  expect_identical(.typst_topic_repeat_values(c("S1", "S2"), c(TRUE, TRUE)), character(0))
  expect_identical(.typst_topic_repeat_values(character(0), logical(0)), character(0))
})

test_that(".typst_content_array writes each text once, and no text as an empty array", {
  expect_identical(.typst_content_array(c("S 1", "S2", "S 1")), "([S 1], [S2],)")
  expect_identical(.typst_content_array("S1"), "([S1],)")
  # An empty text is a text.
  expect_identical(.typst_content_array(""), "([],)")
  expect_identical(.typst_content_array(character(0)), "()")
})

test_that(".typst_column_text writes a number's minus as U+2212 and leaves every other hyphen-minus escaped", {
  # The sign of a number and of its exponent, in an integer and in a double
  # column; a missing value is an empty cell.
  expect_identical(.typst_column_text(c(-3L, 4L, NA)), c("\\u{2212}3", "4", ""))
  expect_identical(
    .typst_column_text(c(-1.5, 1e-10, -1e-10, 2e+10, -Inf, NA)),
    c("\\u{2212}1.5", "1e\\u{2212}10", "\\u{2212}1e\\u{2212}10", "2e\\+10", "\\u{2212}Inf", "")
  )
  # A text, a factor, a date and a date-time are not numbers: their `-` is
  # escaped, which Typst shows as a hyphen-minus.
  expect_identical(.typst_column_text(c("-1.5", "x -2", "1e-10", NA)), c("\\-1.5", "x \\-2", "1e\\-10", ""))
  expect_identical(.typst_column_text(factor(c("-1", "a-b"))), c("\\-1", "a\\-b"))
  expect_identical(.typst_column_text(as.Date(c("2024-01-05", NA))), c("2024\\-01\\-05", ""))
  expect_identical(
    .typst_column_text(as.POSIXct("2024-01-05 10:00:00", tz = "UTC")),
    "2024\\-01\\-05 10:00:00"
  )
  # A raw column is written as given, a number in it too.
  expect_identical(.typst_column_text(c(-1.5, 2), raw = TRUE), c("-1.5", "2"))
  expect_identical(.typst_column_text("$-x$", raw = TRUE), "$-x$")
  # No cell.
  expect_identical(.typst_column_text(numeric(0)), character(0))
  expect_identical(.typst_column_text(character(0)), character(0))
})

test_that("render_typst_table writes the minus of a numeric column, a topic column among them", {
  d <- data.frame(dose = c(-1.5, -1.5), label = c("-1.5", "a-b"), change = c(-2L, 3L))
  attr(d, "tabtibble_topic_continued") <- ""
  out <- capture.output(render_typst_table(d, topic_cols = "dose"))
  expect_identical(
    table_source(out)[5:6],
    c(
      "  tabtibble-topic-first(1, 1)[\\u{2212}1.5], [\\-1.5], [\\u{2212}2],",
      "  tabtibble-topic-more(2, 1)[\\u{2212}1.5], [a\\-b], [3],"
    )
  )
  # The word the column must be wide enough for is the number as shown.
  expect_identical(out[9], "  ([\\u{2212}1.5],),")
  attr(d, "tabtibble_topic_layout") <- "header"
  out <- capture.output(render_typst_table(d, topic_cols = "dose"))
  expect_identical(out[6], "  table.header(level: 2, table.cell(colspan: 2, align: left)[*\\u{2212}1.5*]),")
})

test_that(".typst_string quotes a string for Typst code", {
  expect_identical(.typst_string(c("Part", "a \"b\" \\ c")), c("\"Part\"", "\"a \\\"b\\\" \\\\ c\""))
  expect_identical(.typst_string(character(0)), character(0))
})

test_that("render_typst_table keeps topic columns as columns whose cells repeat their value on a new page", {
  d <- data.frame(
    subject = c("S1", "S1", "S1", "S1", "S2"),
    analyte = c("X", "X", "X", "Y", "X"),
    time    = c(0, 1, 2, 0, 0),
    value   = c(1.5, 2.5, 3.5, 4.5, 5.5)
  )
  out <- capture.output(render_typst_table(d, topic_cols = c("subject", "analyte")))
  # Both columns have a group of more than one row: the values that can be
  # repeated are S1, and X (in its group of three rows).
  defs <- .typst_topic_column_defs(
    "(continued)", c("subject", "analyte"), c("([S1], [S2],)", "([X], [Y],)"), c("([S1],)", "([X],)")
  )
  around <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = TRUE, rows = 5)
  expect_identical(out[1], "```{=typst}")
  expect_identical(out[1 + seq_along(defs)], defs)
  # A cell is "first" on the row that starts its group and "more" on every
  # other row, where it is written with the number of its row: subject S1
  # has four rows and S2 one; analyte X of S1 has three, then Y and X one
  # each. The table has a mark and cells that can be repeated, so it is
  # written to ask for room for the marks, after the function that measures
  # the width it would have.
  expect_identical(
    out[-seq_len(1 + length(defs))],
    c(
      .typst_topic_width_defs(),
      around$open,
      "  columns: 4,",
      "  align: (left, left, right, right,),",
      paste0(
        "  table.header(repeat: true, tabtibble-topic-head(1)[*subject*], tabtibble-topic-head(2)[*analyte*], ",
        "[*time*], [*value*], table.hline(),),"
      ),
      "  tabtibble-topic-first(1, 1)[S1], tabtibble-topic-first(1, 2)[X], [0], [1.5],",
      "  tabtibble-topic-more(2, 1)[S1], tabtibble-topic-more(2, 2)[X], [1], [2.5],",
      "  tabtibble-topic-more(3, 1)[S1], tabtibble-topic-more(3, 2)[X], [2], [3.5],",
      "  tabtibble-topic-more(4, 1)[S1], tabtibble-topic-first(4, 2)[Y], [0], [4.5],",
      "  tabtibble-topic-first(5, 1)[S2], tabtibble-topic-first(5, 2)[X], [0], [5.5],",
      "  table.hline(),",
      ")",
      around$close,
      "```"
    )
  )
  # "column" is the default layout, and it does not read the topic labels:
  # the column header names each topic column.
  attr(d, "tabtibble_topic_layout") <- "column"
  attr(d, "tabtibble_topic_labels") <- TRUE
  expect_identical(capture.output(render_typst_table(d, topic_cols = c("subject", "analyte"))), out)
})

test_that("render_typst_table writes the column topic layout for one row, no rows, a missing value, and only topic columns", {
  # One row: no cell can be repeated, so the table asks for no room. Like
  # every table with topic columns, it is written to be told its rows.
  one <- capture.output(render_typst_table(data.frame(subject = "S1", value = 1), topic_cols = "subject"))
  defs_one <- .typst_topic_column_defs("(continued)", "subject", "([S1],)", "()")
  told_one <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 1)
  expect_identical(
    one,
    c(
      "```{=typst}",
      defs_one,
      told_one$open,
      "  columns: 2,",
      "  align: (left, right,),",
      "  table.header(repeat: true, tabtibble-topic-head(1)[*subject*], [*value*], table.hline(),),",
      "  tabtibble-topic-first(1, 1)[S1], [1],",
      "  table.hline(),",
      ")",
      told_one$close,
      "```"
    )
  )
  # Without rows there is no topic cell, so the functions are not written.
  none <- capture.output(render_typst_table(data.frame(subject = character(0), value = numeric(0)), topic_cols = "subject"))
  expect_identical(
    none,
    c(
      "```{=typst}",
      "#table(",
      "  columns: 2,",
      "  align: (left, right,),",
      "  table.header(repeat: true, [*subject*], [*value*], table.hline(),),",
      "  table.hline(),",
      ")",
      "```"
    )
  )
  # A missing value is an empty cell, in a group of its own. Its repeat is
  # as empty, so the table has no mark to ask room for.
  missing_value <- capture.output(
    render_typst_table(data.frame(subject = c(NA, NA), value = 1:2), topic_cols = "subject")
  )
  expect_identical(missing_value[11:13], c("#let tabtibble-topic-repeats = (", "  (),", ")"))
  expect_identical(
    table_source(missing_value)[c(1, 5:6)],
    c(
      "#let tabtibble-topic-table(tabtibble-topic-first, tabtibble-topic-more) = table(",
      "  tabtibble-topic-first(1, 1)[], [1],",
      "  tabtibble-topic-more(2, 1)[], [2],"
    )
  )
  expect_false(any(grepl("#layout", missing_value, fixed = TRUE)))
  only_topics <- capture.output(
    render_typst_table(data.frame(part = c("A", "A"), subject = c("S1", "S2")), topic_cols = c("part", "subject"))
  )
  around <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = TRUE, rows = 2)
  expect_identical(
    table_source(only_topics),
    c(
      around$open,
      "  columns: 2,",
      "  align: (left, left,),",
      "  table.header(repeat: true, tabtibble-topic-head(1)[*part*], tabtibble-topic-head(2)[*subject*], table.hline(),),",
      "  tabtibble-topic-first(1, 1)[A], tabtibble-topic-first(1, 2)[S1],",
      "  tabtibble-topic-more(2, 1)[A], tabtibble-topic-first(2, 2)[S2],",
      "  table.hline(),",
      ")",
      around$close,
      "```"
    )
  )
})

test_that("the continuation mark is \"(continued)\" by default, another text, or none", {
  expect_identical(resolve_typst_topic_continued(NULL), "(continued)")
  expect_identical(resolve_typst_topic_continued("(cont.)"), "(cont.)")
  expect_identical(resolve_typst_topic_continued(""), "")
  # The mark follows a value after one space: spaces around it are dropped,
  # and a mark of only spaces is no mark.
  expect_identical(resolve_typst_topic_continued("  more "), "more")
  expect_identical(resolve_typst_topic_continued("  "), "")
  # The mark is text, escaped like a cell.
  expect_identical(resolve_typst_topic_continued("*cont_d*"), "\\*cont\\_d\\*")
  for (bad in list(1, NA_character_, c("a", "b"), character(0), TRUE)) {
    expect_error(resolve_typst_topic_continued(bad), regexp = "`tabtibble_topic_continued` must be a single string")
  }
  d <- data.frame(subject = c("S1", "S1"), value = 1:2)
  attr(d, "tabtibble_topic_continued") <- NA_character_
  expect_error(render_typst_table(d, topic_cols = "subject"), regexp = "must be a single string \\(\"\" for no mark\\)")
})

test_that("render_typst_table marks a repeated value in a topic column: by default, with another mark, with none", {
  d <- data.frame(subject = c("S1", "S1", "S2"), value = 1:3)
  default <- capture.output(render_typst_table(d, topic_cols = "subject"))
  # The mark, and the value that can be repeated, which a table with room
  # for it is wide enough for with the mark.
  defs <- .typst_topic_column_defs("(continued)", "subject", "([S1], [S2],)", "([S1],)")
  expect_identical(default[1 + seq_along(defs)], defs)
  expect_identical(default[2], "#let tabtibble-topic-continued = [ (continued)]")
  expect_identical(
    default[8:13],
    c(
      "#let tabtibble-topic-words = (", "  ([S1], [S2],),", ")",
      "#let tabtibble-topic-repeats = (", "  ([S1],),", ")"
    )
  )
  rows <- c(
    "  columns: 2,",
    "  align: (left, right,),",
    "  table.header(repeat: true, tabtibble-topic-head(1)[*subject*], [*value*], table.hline(),),",
    "  tabtibble-topic-first(1, 1)[S1], [1],",
    "  tabtibble-topic-more(2, 1)[S1], [2],",
    "  tabtibble-topic-first(3, 1)[S2], [3],",
    "  table.hline(),",
    ")"
  )
  around <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = TRUE, rows = 3)
  expect_identical(table_source(default), c(around$open, rows, around$close, "```"))
  # Another mark changes its definition, and nothing else.
  attr(d, "tabtibble_topic_continued") <- "(more to come)"
  custom <- capture.output(render_typst_table(d, topic_cols = "subject"))
  expect_identical(custom[2], "#let tabtibble-topic-continued = [ (more to come)]")
  expect_identical(custom[-2], default[-2])
  # No mark: a repeated value is the value alone, and the table has no room
  # to ask for: it is only told which of its rows start a page.
  attr(d, "tabtibble_topic_continued") <- ""
  told <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 3)
  expect_identical(
    capture.output(render_typst_table(d, topic_cols = "subject")),
    c(
      "```{=typst}", .typst_topic_column_defs("", "subject", "([S1], [S2],)", "()"),
      told$open, rows, told$close, "```"
    )
  )
})

test_that("render_typst_table asks for room for the marks only where every column's width is its content's or a length", {
  d <- data.frame(subject = c("S1", "S1", "S2"), time = c("a", "b", "c"), value = 1:3)
  asking <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = TRUE, rows = 3)
  told <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 3)
  for (widths in list(NULL, c("auto", "3cm"), c(time = "2.5em", value = ".5in"), c("12pt", "30mm"))) {
    attr(d, "tabtibble_widths") <- widths
    out <- capture.output(render_typst_table(d, topic_cols = "subject"))
    expect_identical(sum(out == asking$open), 1L)
    expect_identical(sum(out == "#let tabtibble-topic-width(whole) = {"), 1L)
    expect_identical(utils::tail(out, length(asking$close) + 1L), c(asking$close, "```"))
    expect_identical(out[12], "  ([S1],),")
  }
  # A share of the table's width has no width to measure: the table is only
  # told its rows, and has no value to be wide enough for.
  for (widths in list(c("1fr", "auto"), c("auto", "40%"), c(time = "2cm", value = "2.5fr"))) {
    attr(d, "tabtibble_widths") <- widths
    out <- capture.output(render_typst_table(d, topic_cols = "subject"))
    expect_identical(sum(out == told$open), 1L)
    expect_false(any(grepl("tabtibble-topic-width", out, fixed = TRUE)))
    expect_identical(utils::tail(out, length(told$close) + 1L), c(told$close, "```"))
    expect_identical(out[12], "  (),")
    expect_false(any(grepl("#layout", out, fixed = TRUE)))
  }
  # The heading line the same.
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_widths") <- NULL
  expect_identical(
    sum(capture.output(render_typst_table(d, topic_cols = "subject")) == "#let tabtibble-topic-table(tabtibble-topic-line) = table("),
    1L
  )
  attr(d, "tabtibble_widths") <- c("1fr", "auto")
  out <- capture.output(render_typst_table(d, topic_cols = "subject"))
  expect_identical(sum(out == "#table("), 1L)
  expect_false(any(grepl("#layout", out, fixed = TRUE)))
})

test_that("render_typst_table marks a repeated heading line: by default, with another mark, with none", {
  d <- data.frame(Part = c("P1", "P1", "P2"), value = 1:3)
  attr(d, "tabtibble_topic_layout") <- "header"
  default <- capture.output(render_typst_table(d, topic_cols = "Part"))
  claim <- .typst_topic_table(topic_cells = FALSE, marked_lines = TRUE, asks = TRUE, rows = 3)
  expect_identical(
    default,
    c(
      "```{=typst}",
      .typst_topic_continued_defs("(continued)"),
      .typst_topic_line_defs(),
      .typst_topic_width_defs(),
      claim$open,
      "  columns: 1,",
      "  align: (right,),",
      "  table.header(repeat: true, [*value*], table.hline(),),",
      "  table.header(level: 2, table.cell(colspan: 1, align: left, tabtibble-topic-line(1)[*P1*])),",
      "  [1],",
      "  [2],",
      "  table.header(level: 2, table.cell(colspan: 1, align: left, tabtibble-topic-line(2)[*P2*])),",
      "  [3],",
      "  table.hline(),",
      ")",
      claim$close,
      "```"
    )
  )
  attr(d, "tabtibble_topic_continued") <- "(cont.)"
  custom <- capture.output(render_typst_table(d, topic_cols = "Part"))
  expect_identical(custom[2], "#let tabtibble-topic-continued = [ (cont.)]")
  expect_identical(custom[-2], default[-2])
  # No mark: a plain header row, which Typst repeats as it is, and no
  # functions.
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(
    capture.output(render_typst_table(d, topic_cols = "Part")),
    c(
      "```{=typst}",
      "#table(",
      "  columns: 1,",
      "  align: (right,),",
      "  table.header(repeat: true, [*value*], table.hline(),),",
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*P1*]),",
      "  [1],",
      "  [2],",
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*P2*]),",
      "  [3],",
      "  table.hline(),",
      ")",
      "```"
    )
  )
})

test_that("render_typst_table marks the repeated heading line and the repeated column values of a mixed layout", {
  d <- data.frame(Part = c("P1", "P1", "P2"), Subject = c("S1", "S1", "S1"), value = 1:3)
  attr(d, "tabtibble_topic_layout") <- c("header", "column")
  default <- capture.output(render_typst_table(d, topic_cols = c("Part", "Subject")))
  # The functions of the column, with the mark's definition, and then those
  # of the heading line, which use the same mark.
  defs <- c(
    .typst_topic_column_defs("(continued)", "Subject", "([S1],)", "([S1],)"),
    .typst_topic_line_defs()
  )
  expect_identical(default[1 + seq_along(defs)], defs)
  expect_identical(sum(grepl("#let tabtibble-topic-continued", default, fixed = TRUE)), 1L)
  # The table is a function of the functions of both.
  claim <- .typst_topic_table(topic_cells = TRUE, marked_lines = TRUE, asks = TRUE, rows = 3)
  expect_identical(
    table_source(default),
    c(
      claim$open,
      "  columns: 2,",
      "  align: (left, right,),",
      "  table.header(repeat: true, tabtibble-topic-head(1)[*Subject*], [*value*], table.hline(),),",
      "  table.header(level: 2, table.cell(colspan: 2, align: left, tabtibble-topic-line(1)[*P1*])),",
      "  tabtibble-topic-first(1, 1)[S1], [1],",
      "  tabtibble-topic-more(2, 1)[S1], [2],",
      "  table.header(level: 2, table.cell(colspan: 2, align: left, tabtibble-topic-line(2)[*P2*])),",
      "  tabtibble-topic-first(3, 1)[S1], [3],",
      "  table.hline(),",
      ")",
      claim$close,
      "```"
    )
  )
  # No mark: the heading line is a plain header row again, and the column
  # keeps its functions.
  attr(d, "tabtibble_topic_continued") <- ""
  none <- capture.output(render_typst_table(d, topic_cols = c("Part", "Subject")))
  defs_none <- .typst_topic_column_defs("", "Subject", "([S1],)", "()")
  expect_identical(none[1 + seq_along(defs_none)], defs_none)
  expect_false(any(grepl("tabtibble-topic-line", none, fixed = TRUE)))
  expect_identical(
    table_source(none)[c(5, 8)],
    c(
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*P1*]),",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*P2*]),"
    )
  )
})

test_that("resolve_typst_topic_layout gives each topic column \"column\" (the default) or \"header\"", {
  topics <- c("Part", "Treatment", "Subject")
  expect_identical(resolve_typst_topic_layout(NULL, topics), c("column", "column", "column"))
  # One value is for every topic column.
  expect_identical(resolve_typst_topic_layout("column", topics), c("column", "column", "column"))
  expect_identical(resolve_typst_topic_layout("header", topics), c("header", "header", "header"))
  # One value for each, in the topic columns' order or named by them.
  expect_identical(resolve_typst_topic_layout(c("header", "column", "column"), topics), c("header", "column", "column"))
  expect_identical(
    resolve_typst_topic_layout(c(Subject = "column", Part = "header", Treatment = "header"), topics),
    c("header", "header", "column")
  )
  expect_identical(resolve_typst_topic_layout(c(Subject = "header"), "Subject"), "header")
  # A table without topic columns has none to place.
  expect_identical(resolve_typst_topic_layout(NULL), character(0))
  expect_identical(resolve_typst_topic_layout("header"), character(0))
})

test_that("resolve_typst_topic_layout refuses values that are not a layout, or not one for each topic column", {
  topics <- c("Part", "Subject")
  d <- data.frame(Part = "A", Subject = "S1", value = 1)
  for (bad in list("row", 1, NA_character_, c("column", NA), character(0), TRUE, c("header", "row"))) {
    expect_error(
      resolve_typst_topic_layout(bad, topics),
      regexp = "`tabtibble_topic_layout` must be \"column\" or \"header\", once for all the topic columns or once for each"
    )
    attr(d, "tabtibble_topic_layout") <- bad
    expect_error(
      render_typst_table(d, topic_cols = topics),
      regexp = "`tabtibble_topic_layout` must be \"column\" or \"header\""
    )
  }
  expect_error(
    resolve_typst_topic_layout(c("header", "column", "column"), topics),
    regexp = "must be a single value, or one value for each of the 2 topic column\\(s\\), named or in their order"
  )
  expect_error(
    resolve_typst_topic_layout(c("header", "column"), character(0)),
    regexp = "one value for each of the 0 topic column\\(s\\)"
  )
  expect_error(
    resolve_typst_topic_layout(c(Part = "header", "column"), topics),
    regexp = "`tabtibble_topic_layout` must name every value or none of them"
  )
  expect_error(
    resolve_typst_topic_layout(c(Part = "header", Part = "column"), topics),
    regexp = "`tabtibble_topic_layout` names column\\(s\\) more than once: 'Part'"
  )
  expect_error(
    resolve_typst_topic_layout(c(Part = "header", value = "column"), topics),
    regexp = "`tabtibble_topic_layout` names column\\(s\\) that are not topic columns: 'value'"
  )
  expect_error(
    resolve_typst_topic_layout(c(Part = "header"), topics),
    regexp = "`tabtibble_topic_layout` is missing an entry for topic column\\(s\\): 'Subject'"
  )
})

test_that("only the outermost topic columns can be in the heading line", {
  topics <- c("Part", "Treatment", "Subject")
  expect_error(
    resolve_typst_topic_layout(c("column", "header", "column"), topics),
    regexp = paste0(
      "`tabtibble_topic_layout` puts the topic column 'Treatment' in the heading line and 'Part', which is ",
      "outside it, in a column: only the outermost topic columns can be in the heading line"
    )
  )
  expect_error(
    resolve_typst_topic_layout(c(Subject = "header", Part = "header", Treatment = "column"), topics),
    regexp = "puts the topic column 'Subject' in the heading line and 'Treatment', which is outside it, in a column"
  )
  d <- data.frame(Part = "A", Subject = "S1", value = 1)
  attr(d, "tabtibble_topic_layout") <- c("column", "header")
  expect_error(
    render_typst_table(d, topic_cols = c("Part", "Subject")),
    regexp = "\\(\"header\" values first, then \"column\"\\)"
  )
})

test_that("a heading line needs a column under it", {
  d <- data.frame(part = "A", subject = "S1")
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  expect_error(
    render_typst_table(d, topic_cols = c("part", "subject")),
    regexp = "`tabtibble_topic_layout = \"header\"` needs at least one column that is not a topic column"
  )
  # A topic column shown as a column is one.
  attr(d, "tabtibble_topic_layout") <- c("header", "column")
  attr(d, "tabtibble_topic_continued") <- ""
  told <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 1)
  expect_identical(
    table_source(capture.output(render_typst_table(d, topic_cols = c("part", "subject")))),
    c(
      told$open,
      "  columns: 1,",
      "  align: (left,),",
      "  table.header(repeat: true, tabtibble-topic-head(1)[*subject*], table.hline(),),",
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*A*]),",
      "  tabtibble-topic-first(1, 1)[S1],",
      "  table.hline(),",
      ")",
      told$close,
      "```"
    )
  )
})

test_that("render_typst_table puts one topic column in the heading line over one topic column", {
  d <- data.frame(
    Part = c("P1", "P1", "P1", "P2"),
    Subject = c("S1", "S1", "S2", "S2"),
    value = 1:4
  )
  attr(d, "tabtibble_topic_layout") <- c("header", "column")
  attr(d, "tabtibble_topic_continued") <- ""
  attr(d, "tabtibble_topic_labels") <- TRUE
  out <- capture.output(render_typst_table(d, topic_cols = c("Part", "Subject")))
  # The functions are those of the one topic column that is a column.
  defs <- .typst_topic_column_defs("", "Subject", "([S1], [S2],)", "()")
  expect_identical(out[1 + seq_along(defs)], defs)
  # Subject S2 starts a group again under the heading line of P2, although
  # its value is that of the row above.
  told <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 4)
  expect_identical(
    table_source(out),
    c(
      told$open,
      "  columns: 2,",
      "  align: (left, right,),",
      "  table.header(repeat: true, tabtibble-topic-head(1)[*Subject*], [*value*], table.hline(),),",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*Part: P1*]),",
      "  tabtibble-topic-first(1, 1)[S1], [1],",
      "  tabtibble-topic-more(2, 1)[S1], [2],",
      "  tabtibble-topic-first(3, 1)[S2], [3],",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*Part: P2*]),",
      "  tabtibble-topic-first(4, 1)[S2], [4],",
      "  table.hline(),",
      ")",
      told$close,
      "```"
    )
  )
  # Named by topic column, in any order, it is the same table.
  attr(d, "tabtibble_topic_layout") <- c(Subject = "column", Part = "header")
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(capture.output(render_typst_table(d, topic_cols = c("Part", "Subject"))), out)
})

test_that("render_typst_table puts one topic column in the heading line over two topic columns", {
  d <- data.frame(
    Part = c("P1", "P1", "P1", "P2"),
    Treatment = c("10 mg", "10 mg", "20 mg", "10 mg"),
    Subject = c("S1", "S1", "S1", "S1"),
    Parameter = c("cmax", "tmax", "cmax", "cmax"),
    value = 1:4
  )
  attr(d, "tabtibble_topic_layout") <- c("header", "column", "column")
  attr(d, "tabtibble_topic_continued") <- ""
  attr(d, "tabtibble_header_cols") <- 1
  attr(d, "tabtibble_widths") <- c(Parameter = "3cm", value = "auto")
  out <- capture.output(render_typst_table(d, topic_cols = c("Part", "Treatment", "Subject")))
  defs <- .typst_topic_column_defs("", c("Treatment", "Subject"), c("([10], [mg], [20],)", "([S1],)"), c("()", "()"))
  expect_identical(out[1 + seq_along(defs)], defs)
  # The widths and the row-header rule count from after the two topic
  # columns that are columns; the heading line spans all four columns.
  told <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 4)
  expect_identical(
    table_source(out),
    c(
      told$open,
      "  columns: (auto, auto, 3cm, auto,),",
      "  align: (left, left, left, right,),",
      "  table.vline(x: 3),",
      paste0(
        "  table.header(repeat: true, tabtibble-topic-head(1)[*Treatment*], tabtibble-topic-head(2)[*Subject*], ",
        "[*Parameter*], [*value*], table.hline(),),"
      ),
      "  table.header(level: 2, table.cell(colspan: 4, align: left)[*P1*]),",
      "  tabtibble-topic-first(1, 1)[10 mg], tabtibble-topic-first(1, 2)[S1], [cmax], [1],",
      "  tabtibble-topic-more(2, 1)[10 mg], tabtibble-topic-more(2, 2)[S1], [tmax], [2],",
      "  tabtibble-topic-first(3, 1)[20 mg], tabtibble-topic-first(3, 2)[S1], [cmax], [3],",
      "  table.header(level: 2, table.cell(colspan: 4, align: left)[*P2*]),",
      "  tabtibble-topic-first(4, 1)[10 mg], tabtibble-topic-first(4, 2)[S1], [cmax], [4],",
      "  table.hline(),",
      ")",
      told$close,
      "```"
    )
  )
})

test_that("render_typst_table puts two topic columns in the heading line over one topic column", {
  d <- data.frame(
    Part = c("P1", "P1", "P1", "P2"),
    Treatment = c("10 mg", "10 mg", "20 mg", "10 mg"),
    Subject = c("S1", "S1", "S1", NA),
    value = 1:4
  )
  attr(d, "tabtibble_topic_layout") <- c("header", "header", "column")
  attr(d, "tabtibble_topic_continued") <- ""
  attr(d, "tabtibble_topic_labels") <- TRUE
  out <- capture.output(render_typst_table(d, topic_cols = c("Part", "Treatment", "Subject")))
  defs <- .typst_topic_column_defs("", "Subject", "([S1],)", "()")
  expect_identical(out[1 + seq_along(defs)], defs)
  # A new line where the treatment changes within a part, and where the
  # part changes with the same treatment.
  told <- .typst_topic_table(topic_cells = TRUE, marked_lines = FALSE, asks = FALSE, rows = 4)
  expect_identical(
    table_source(out),
    c(
      told$open,
      "  columns: 2,",
      "  align: (left, right,),",
      "  table.header(repeat: true, tabtibble-topic-head(1)[*Subject*], [*value*], table.hline(),),",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*Part: P1, Treatment: 10 mg*]),",
      "  tabtibble-topic-first(1, 1)[S1], [1],",
      "  tabtibble-topic-more(2, 1)[S1], [2],",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*Part: P1, Treatment: 20 mg*]),",
      "  tabtibble-topic-first(3, 1)[S1], [3],",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*Part: P2, Treatment: 10 mg*]),",
      "  tabtibble-topic-first(4, 1)[], [4],",
      "  table.hline(),",
      ")",
      told$close,
      "```"
    )
  )
})

test_that("render_typst_table emits the exact expected Typst for a two-level topic fixture in the header layout", {
  d <- data.frame(
    subject = c("S1", "S1", "S2"),
    analyte = c("X", "Y", "X"),
    time    = c(0, 0, 0),
    value   = c(1.5, 2.5, 3.5)
  )
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  out <- capture.output(render_typst_table(d, topic_cols = c("subject", "analyte")))
  expect_identical(
    out,
    c(
      "```{=typst}",
      "#table(",
      "  columns: 2,",
      "  align: (right, right,),",
      "  table.header(repeat: true, [*time*], [*value*], table.hline(),),",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*S1, X*]),",
      "  [0], [1.5],",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*S1, Y*]),",
      "  [0], [2.5],",
      "  table.header(level: 2, table.cell(colspan: 2, align: left)[*S2, X*]),",
      "  [0], [3.5],",
      "  table.hline(),",
      ")",
      "```"
    )
  )
})

test_that("render_typst_table emits an ordinary repeating-header table without topic_cols", {
  d <- data.frame(x = 1:2, y = c("a", "b"))
  out <- capture.output(render_typst_table(d))
  expect_identical(
    out,
    c(
      "```{=typst}",
      "#table(",
      "  columns: 2,",
      "  align: (right, left,),",
      "  table.header(repeat: true, [*x*], [*y*], table.hline(),),",
      "  [1], [a],",
      "  [2], [b],",
      "  table.hline(),",
      ")",
      "```"
    )
  )
  expect_no_match(paste(out, collapse = "\n"), "table.header(level:", fixed = TRUE)
})

test_that("render_typst_table escapes Typst-significant characters in cell and topic text", {
  d <- data.frame(subject = "S1*", value = "a_b")
  out <- paste(capture.output(render_typst_table(d, topic_cols = "subject")), collapse = "\n")
  expect_match(out, "tabtibble-topic-first(1, 1)[S1\\*]", fixed = TRUE)
  expect_match(out, "[a\\_b]", fixed = TRUE)
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  out_header <- paste(capture.output(render_typst_table(d, topic_cols = "subject")), collapse = "\n")
  # the topic header wraps the (already-escaped) value in bold markers: *<escaped>*
  expect_match(out_header, "[*S1\\**]", fixed = TRUE)
  expect_match(out_header, "[a\\_b]", fixed = TRUE)
})

test_that("render_typst_table right-aligns numeric columns and left-aligns others by default", {
  d <- data.frame(n = 1, s = "a")
  out <- capture.output(render_typst_table(d))
  expect_match(out[4], "align: \\(right, left,\\)")
})

test_that("render_typst_table honors an explicit named tabtibble_align attribute", {
  d <- data.frame(n = 1, s = "a")
  attr(d, "tabtibble_align") <- c(n = "center", s = "right")
  out <- capture.output(render_typst_table(d))
  expect_match(out[4], "align: \\(center, right,\\)")
})

test_that("render_typst_table errors on an invalid tabtibble_align value", {
  d <- data.frame(n = 1)
  attr(d, "tabtibble_align") <- c(n = "sideways")
  expect_error(render_typst_table(d), regexp = "must be")
})

test_that("resolve_typst_align errors when a named tabtibble_align is missing a column", {
  d <- data.frame(n = 1, s = "a")
  expect_error(
    resolve_typst_align(d, c(n = "left")),
    regexp = "missing an entry for column\\(s\\): 's'"
  )
})

test_that("resolve_typst_align errors when an unnamed tabtibble_align has the wrong length", {
  d <- data.frame(n = 1, s = "a")
  expect_error(
    resolve_typst_align(d, c("left")),
    regexp = "must be named, or the same length"
  )
})

test_that(".typst_header_cell(bold = FALSE) omits the bold markers", {
  expect_identical(.typst_header_cell("x", bold = FALSE), "[x]")
})

test_that("render_typst_table handles NA cells as empty", {
  d <- data.frame(x = c(1, NA))
  out <- paste(capture.output(render_typst_table(d)), collapse = "\n")
  expect_match(out, "[]", fixed = TRUE)
})

test_that("render_backend_table dispatches to the typst backend under Quarto", {
  d <- data.frame(x = 1)
  with_tabtibble_render_mode("quarto", with_tabtibble_backend("typst", {
    out <- paste(capture.output(render_backend_table(d)), collapse = "\n")
    expect_match(out, "{=typst}", fixed = TRUE)
    expect_match(out, "#table(", fixed = TRUE)
  }))
})

test_that("the typst backend is given the table's caption, to name the table in a refusal", {
  d <- data.frame(subject = c("S1", "S1"), value = 1:2)
  with_tabtibble_render_mode("quarto", with_tabtibble_backend("typst", {
    out <- capture.output(render_backend_table(d, topic_cols = "subject", caption = "Listing of things"))
    expect_identical(out[6], "#let tabtibble-topic-where = \"in the table \\\"Listing of things\\\", \"")
    # The caption is not written with the table: Quarto's wrapper has it.
    expect_identical(sum(grepl("Listing of things", out, fixed = TRUE)), 1L)
    # Without a caption the messages name no table.
    expect_identical(capture.output(render_backend_table(d, topic_cols = "subject"))[6], "#let tabtibble-topic-where = \"\"")
  }))
})

test_that("resolve_typst_caption gives a single string, or NULL for no caption", {
  expect_null(resolve_typst_caption(NULL))
  expect_null(resolve_typst_caption(NA))
  expect_null(resolve_typst_caption(""))
  expect_null(resolve_typst_caption("  "))
  expect_identical(resolve_typst_caption("A caption"), "A caption")
  expect_identical(resolve_typst_caption(factor("A caption")), "A caption")
  expect_error(resolve_typst_caption(c("a", "b")), regexp = "`caption` must be a single string")
  expect_error(resolve_typst_caption(character(0)), regexp = "`caption` must be a single string")
})

test_that("render_backend_table falls back to markdown for the typst backend outside Quarto", {
  d <- data.frame(x = 1)
  with_tabtibble_render_mode("rmarkdown", with_tabtibble_backend("typst", {
    out <- paste(capture.output(render_backend_table(d)), collapse = "\n")
    expect_no_match(out, "{=typst}", fixed = TRUE)
    expect_match(out, "|", fixed = TRUE)
  }))
})

test_that("markdown/tinytable/gt/flextable backends ignore topic_cols gracefully (values repeat)", {
  d <- data.frame(subject = c("S1", "S1"), value = 1:2)
  with_tabtibble_backend("markdown", {
    out <- paste(capture.output(render_backend_table(d, topic_cols = "subject")), collapse = "\n")
    expect_identical(lengths(regmatches(out, gregexpr("S1", out))), 2L)
  })
})

test_that("the other backends ignore the Typst-only attributes, and escape a raw column like any other", {
  d <- data.frame(Parameter = c("r.squared", "lambda.z"), Name = c("$r^2$", NA), Value = 1:2)
  attr(d, "tabtibble_header_cols") <- 1
  attr(d, "tabtibble_widths") <- c("auto", "1fr", "auto")
  attr(d, "tabtibble_topic_labels") <- TRUE
  attr(d, "tabtibble_typst_raw") <- "Name"
  with_tabtibble_render_mode("quarto", with_tabtibble_backend("markdown", {
    out <- paste(capture.output(render_backend_table(d)), collapse = "\n")
    expect_match(out, "\\$r^2\\$", fixed = TRUE)
    expect_no_match(out, "vline", fixed = TRUE)
  }))
  # The typst backend falls back to markdown outside Quarto, escaping the raw
  # column there too.
  with_tabtibble_render_mode("rmarkdown", with_tabtibble_backend("typst", {
    out <- paste(capture.output(render_backend_table(d)), collapse = "\n")
    expect_match(out, "\\$r^2\\$", fixed = TRUE)
  }))
  for (backend in c("tinytable", "gt", "flextable")) {
    skip_if_not_installed(backend)
    with_tabtibble_render_mode("quarto", with_tabtibble_backend(backend, {
      expect_no_error(utils::capture.output(render_backend_table(d)))
    }))
  }
})

test_that("emit_typst_breakable_figure_rule emits the expected raw block", {
  out <- capture.output(emit_typst_breakable_figure_rule())
  expect_identical(
    out,
    c(
      "```{=typst}",
      "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)",
      "```",
      ""
    )
  )
})

test_that("knit_print emits the breakable-figure rule before the div, only for the typst backend under Quarto", {
  d_tab <- new_tab_tibble(
    tibble::tibble(table = list(data.frame(x = 1)), caption = "x", label = "typ")
  )
  with_tabtibble_render_mode("quarto", with_tabtibble_auto_asis(FALSE, {
    with_tabtibble_backend("typst", {
      out <- capture.output(suppressWarnings(knit_print(d_tab)))
      expect_identical(out[1], "```{=typst}")
      expect_true(any(grepl("breakable: true", out, fixed = TRUE)))
      expect_true(which(grepl("breakable: true", out, fixed = TRUE)) < which(out == "::: {#tbl-typ}"))
    })
    with_tabtibble_backend("markdown", {
      out <- capture.output(suppressWarnings(knit_print(d_tab)))
      expect_false(any(grepl("breakable: true", out, fixed = TRUE)))
    })
  }))
})

test_that("render_typst_table frames the data with a rule under the header and one at the end, even with no rows", {
  out <- capture.output(render_typst_table(data.frame(x = numeric(0))))
  expect_identical(
    out,
    c(
      "```{=typst}",
      "#table(",
      "  columns: 1,",
      "  align: (right,),",
      "  table.header(repeat: true, [*x*], table.hline(),),",
      "  table.hline(),",
      ")",
      "```"
    )
  )
})

test_that("render_typst_table separates the row-header columns with a vertical rule", {
  d <- data.frame(Option = c("a", "b"), Value = 1:2, Default = 1:2)
  attr(d, "tabtibble_header_cols") <- 1
  out <- capture.output(render_typst_table(d))
  expect_identical(
    out[3:6],
    c(
      "  columns: 3,",
      "  align: (left, right, right,),",
      "  table.vline(x: 1),",
      "  table.header(repeat: true, [*Option*], [*Value*], [*Default*], table.hline(),),"
    )
  )
  # None, the default, writes no vertical rule.
  attr(d, "tabtibble_header_cols") <- 0
  expect_no_match(paste(capture.output(render_typst_table(d)), collapse = "\n"), "vline", fixed = TRUE)
})

test_that("render_typst_table refuses a tabtibble_header_cols that is not a count of leading data columns", {
  d <- data.frame(a = 1, b = 2)
  for (bad in list(2, -1, 1.5, NA_real_, c(1, 1), "1")) {
    attr(d, "tabtibble_header_cols") <- bad
    expect_error(render_typst_table(d), regexp = "`tabtibble_header_cols` must be a single whole number from 0 to 1")
  }
})

test_that("render_typst_table sets column widths from tabtibble_widths, named or in order", {
  d <- data.frame(Option = "a", Description = "b")
  attr(d, "tabtibble_widths") <- c(Description = "1fr", Option = "auto")
  expect_identical(capture.output(render_typst_table(d))[3], "  columns: (auto, 1fr,),")
  attr(d, "tabtibble_widths") <- c("3cm", "40%")
  expect_identical(capture.output(render_typst_table(d))[3], "  columns: (3cm, 40%,),")
  # Widths are for the data columns. A topic column shown as a column takes
  # its automatic width, and one shown in the header line takes none.
  d_topic <- data.frame(subject = "S1", Option = "a", Description = "b")
  attr(d_topic, "tabtibble_widths") <- c("3cm", "2.5fr")
  out_topic <- capture.output(render_typst_table(d_topic, topic_cols = "subject"))
  expect_identical(table_source(out_topic)[2], "  columns: (auto, 3cm, 2.5fr,),")
  attr(d_topic, "tabtibble_topic_layout") <- "header"
  attr(d_topic, "tabtibble_topic_continued") <- ""
  expect_identical(capture.output(render_typst_table(d_topic, topic_cols = "subject"))[3], "  columns: (3cm, 2.5fr,),")
})

test_that("resolve_typst_widths gives leading columns their automatic width", {
  d <- data.frame(a = 1, b = 2)
  expect_identical(resolve_typst_widths(d, NULL, n_lead = 2L), "4")
  expect_identical(resolve_typst_widths(d, c("1fr", "2cm"), n_lead = 2L), "(auto, auto, 1fr, 2cm,)")
  expect_identical(resolve_typst_widths(d, c("1fr", "2cm"), n_lead = 0L), "(1fr, 2cm,)")
})

test_that("render_typst_table counts the row-header rule and the alignment after the topic columns shown as columns", {
  d <- data.frame(part = "A", subject = "S1", Parameter = "cmax", Value = 1)
  attr(d, "tabtibble_header_cols") <- 1
  attr(d, "tabtibble_align") <- c(Parameter = "center", Value = "right")
  out <- capture.output(render_typst_table(d, topic_cols = c("part", "subject")))
  expect_identical(
    table_source(out)[2:5],
    c(
      "  columns: 4,",
      "  align: (left, left, center, right,),",
      "  table.vline(x: 3),",
      "  table.header(repeat: true, tabtibble-topic-head(1)[*part*], tabtibble-topic-head(2)[*subject*], [*Parameter*], [*Value*], table.hline(),),"
    )
  )
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(
    capture.output(render_typst_table(d, topic_cols = c("part", "subject")))[3:6],
    c(
      "  columns: 2,",
      "  align: (center, right,),",
      "  table.vline(x: 1),",
      "  table.header(repeat: true, [*Parameter*], [*Value*], table.hline(),),"
    )
  )
})

test_that("resolve_typst_widths refuses widths that are missing, the wrong length, or not Typst track sizes", {
  d <- data.frame(a = 1, b = 2)
  expect_error(resolve_typst_widths(d, c(a = "auto")), regexp = "missing an entry for column\\(s\\): 'b'")
  expect_error(resolve_typst_widths(d, "auto"), regexp = "must be named, or the same length")
  expect_error(resolve_typst_widths(d, c("auto", "wide")), regexp = "must be Typst track sizes.*'wide'")
  expect_error(resolve_typst_widths(d, c("auto", NA)), regexp = "must be Typst track sizes.*NA")
  expect_error(resolve_typst_widths(d, c(1, 2)), regexp = "must be a character vector")
  expect_identical(resolve_typst_widths(d, NULL), "2")
})

test_that("resolve_typst_widths takes every name or none, each a data column once", {
  d <- data.frame(a = 1, b = 2)
  # A partly named vector is refused, not read by its names alone.
  expect_error(resolve_typst_widths(d, c(a = "1fr", "2fr")), regexp = "`tabtibble_widths` must name every width or none")
  # A name that is not a column is named in the error, even beside a
  # missing column.
  expect_error(
    resolve_typst_widths(d, c(a = "1fr", z = "2fr")),
    regexp = "`tabtibble_widths` names column\\(s\\) that are not data columns: 'z'"
  )
  expect_error(
    resolve_typst_widths(d, c(a = "1fr", b = "2fr", c = "auto")),
    regexp = "not data columns: 'c'"
  )
  expect_error(
    resolve_typst_widths(d, c(a = "1fr", a = "2fr", b = "auto")),
    regexp = "`tabtibble_widths` names column\\(s\\) more than once: 'a'"
  )
})

test_that("resolve_typst_widths accepts lengths and fractions with or without a leading zero", {
  d <- data.frame(a = 1, b = 2, c = 3, d = 4)
  expect_identical(resolve_typst_widths(d, c(".5cm", "0.5fr", "12.25pt", "auto")), "(.5cm, 0.5fr, 12.25pt, auto,)")
  expect_error(resolve_typst_widths(d, c("5.cm", "1fr", "1fr", "1fr")), regexp = "'5.cm'")
})

test_that("render_typst_table refuses a tabtibble_topic_labels that is not a single TRUE or FALSE", {
  d <- data.frame(subject = "S1", value = 1)
  for (bad in list("yes", 1, NA, c(TRUE, TRUE), logical(0))) {
    attr(d, "tabtibble_topic_labels") <- bad
    expect_error(
      render_typst_table(d, topic_cols = "subject"),
      regexp = "`tabtibble_topic_labels` must be a single TRUE or FALSE"
    )
  }
  attr(d, "tabtibble_topic_labels") <- FALSE
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(
    capture.output(render_typst_table(d, topic_cols = "subject"))[6],
    "  table.header(level: 2, table.cell(colspan: 1, align: left)[*S1*]),"
  )
})

test_that("render_typst_table escapes column names in the column header and in topic headers", {
  d <- data.frame(`Sub_ject` = "S1", `AUC*` = 1, `Cmax#1` = 2, check.names = FALSE)
  out_column <- capture.output(render_typst_table(d, topic_cols = "Sub_ject"))
  expect_identical(
    table_source(out_column)[4],
    "  table.header(repeat: true, tabtibble-topic-head(1)[*Sub\\_ject*], [*AUC\\**], [*Cmax\\#1*], table.hline(),),"
  )
  # The name and the caption in the error messages are Typst strings,
  # escaped as such.
  d_quote <- data.frame(`Sub"ject\\` = "S1", value = 1, check.names = FALSE)
  expect_identical(
    capture.output(render_typst_table(d_quote, topic_cols = "Sub\"ject\\", caption = "A \"quoted\" \\ caption"))[6:7],
    c(
      "#let tabtibble-topic-where = \"in the table \\\"A \\\"quoted\\\" \\\\ caption\\\", \"",
      "#let tabtibble-topic-names = (\"Sub\\\"ject\\\\\",)"
    )
  )
  attr(d, "tabtibble_topic_labels") <- TRUE
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  out <- capture.output(render_typst_table(d, topic_cols = "Sub_ject"))
  expect_identical(out[5], "  table.header(repeat: true, [*AUC\\**], [*Cmax\\#1*], table.hline(),),")
  expect_identical(out[6], "  table.header(level: 2, table.cell(colspan: 2, align: left)[*Sub\\_ject: S1*]),")
})

test_that("resolve_typst_header_cols says so when every column is a topic column", {
  d <- data.frame(subject = "S1")
  attr(d, "tabtibble_header_cols") <- 1
  expect_error(
    render_typst_table(d, topic_cols = "subject"),
    regexp = "`tabtibble_header_cols` cannot be set on a table whose every column is a topic column"
  )
})

test_that("render_typst_table names each topic value's column with tabtibble_topic_labels", {
  d <- data.frame(Part = c("A", "A"), Subject = c("S001", "S_2"), value = 1:2)
  attr(d, "tabtibble_topic_labels") <- TRUE
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  out <- capture.output(render_typst_table(d, topic_cols = c("Part", "Subject")))
  expect_identical(
    out[6:9],
    c(
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*Part: A, Subject: S001*]),",
      "  [1],",
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*Part: A, Subject: S\\_2*]),",
      "  [2],"
    )
  )
  # Without the attribute, a topic header is the values alone.
  attr(d, "tabtibble_topic_labels") <- NULL
  out_plain <- capture.output(render_typst_table(d, topic_cols = c("Part", "Subject")))
  expect_identical(out_plain[6], "  table.header(level: 2, table.cell(colspan: 1, align: left)[*A, S001*]),")
})

test_that("render_typst_table writes one topic header line per group, also when only an outer topic changes", {
  d <- data.frame(Part = c("A", "B", "B"), Subject = c("S1", "S1", "S1"), value = 1:3)
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  out <- capture.output(render_typst_table(d, topic_cols = c("Part", "Subject")))
  expect_identical(
    out[6:10],
    c(
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*A, S1*]),",
      "  [1],",
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*B, S1*]),",
      "  [2],",
      "  [3],"
    )
  )
})

test_that("a text with nothing to show is blank, by one definition", {
  blank <- c("", " ", "	", "
", " ", "   ", "  ", "​")
  expect_identical(.typst_is_blank(blank), rep(TRUE, length(blank)))
  expect_identical(.typst_is_blank(c("a", " a ", " a", "-", "~", ".")), rep(FALSE, 6))
  expect_identical(.typst_is_blank(character(0)), logical(0))
  expect_identical(.typst_trim(c(" a b ", " a b ", " ", "")), c("a b", "a b", "", ""))
  # The heading line, the mark and the caption all ask it: a no-break space
  # alone is a blank value, no mark, and no caption.
  expect_identical(.typst_topic_line(c("Part", "Subject"), c(" ", "S1"), labels = FALSE), "(blank), S1")
  expect_identical(resolve_typst_topic_continued(" "), "")
  expect_identical(resolve_typst_topic_continued(" more "), "more")
  expect_null(resolve_typst_caption(" "))
})

test_that("a topic header line writes a value with nothing to show as (blank), or (missing)", {
  expect_identical(.typst_topic_line(c("Part", "Subject"), c("A", "S1"), labels = FALSE), "A, S1")
  expect_identical(.typst_topic_line(c("Part", "Subject"), c("A", ""), labels = FALSE), "A, (blank)")
  expect_identical(.typst_topic_line(c("Part", "Subject"), c("", " "), labels = FALSE), "(blank), (blank)")
  expect_identical(.typst_topic_line(c("Part", "Subject"), c("", "S1"), labels = TRUE), "Part: (blank), Subject: S1")
  expect_identical(.typst_topic_line("Part", "", labels = FALSE), "(blank)")
  expect_identical(
    .typst_topic_line(c("Part", "Subject"), c("", ""), labels = TRUE, missing = c(TRUE, FALSE)),
    "Part: (missing), Subject: (blank)"
  )
  # A missing and an empty value are two groups, and read differently.
  d <- data.frame(Part = c("A", "A", "A"), Subject = c("", NA, "S1"), value = 1:3)
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  out <- capture.output(render_typst_table(d, topic_cols = c("Part", "Subject")))
  expect_identical(
    out[6:11],
    c(
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*A, (blank)*]),",
      "  [1],",
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*A, (missing)*]),",
      "  [2],",
      "  table.header(level: 2, table.cell(colspan: 1, align: left)[*A, S1*]),",
      "  [3],"
    )
  )
  d_one <- data.frame(Subject = NA, value = 1)
  attr(d_one, "tabtibble_topic_layout") <- "header"
  attr(d_one, "tabtibble_topic_continued") <- ""
  expect_identical(
    capture.output(render_typst_table(d_one, topic_cols = "Subject"))[6],
    "  table.header(level: 2, table.cell(colspan: 1, align: left)[*(missing)*]),"
  )
})

test_that("render_typst_table writes tabtibble_typst_raw columns as given and escapes the others", {
  d <- data.frame(Parameter = "r_sq", Name = "$r^2$")
  attr(d, "tabtibble_typst_raw") <- "Name"
  out <- capture.output(render_typst_table(d))
  expect_identical(out[6], "  [r\\_sq], [$r^2$],")
  attr(d, "tabtibble_typst_raw") <- NULL
  expect_identical(capture.output(render_typst_table(d))[6], "  [r\\_sq], [\\$r^2\\$],")
})

test_that("render_typst_table refuses tabtibble_typst_raw columns that are not data columns", {
  d <- data.frame(subject = "S1", Name = "$x$")
  attr(d, "tabtibble_typst_raw") <- c("Name", "subject")
  expect_error(render_typst_table(d, topic_cols = "subject"), regexp = "not data columns: 'subject'")
  attr(d, "tabtibble_typst_raw") <- "missing"
  expect_error(render_typst_table(d), regexp = "not data columns: 'missing'")
})
