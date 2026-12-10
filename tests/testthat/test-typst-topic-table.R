# The parts of the source render_typst_table() wrote for a table with topic
# columns: the fence around it, the Typst functions (`defs`), the table's
# data (`data`), the function that builds the table (`builder`) and its
# call (`call`).
typst_parts <- function(out) {
  heads <- which(startsWith(out, "#let tabtibble-topic-heads = "))
  builder <- which(out == "#let tabtibble-topic-table(form, first, more, head, line) = {")
  end <- which(out == "}")
  end <- end[end > builder][[1]]
  list(
    fence = out[c(1, length(out))],
    defs = out[2:(heads - 1)],
    data = out[heads:(builder - 1)],
    builder = out[builder:end],
    call = out[(end + 1):(length(out) - 1)]
  )
}

test_that("what every table with topic columns has is exactly this", {
  expect_identical(
    .typst_topic_shared_defs("(continued)", c("Part", "Sub\"ject\\")),
    c(
      "#let tabtibble-topic-continued = [ (continued)]",
      "#let tabtibble-topic-room(width, body, mark) = (",
      "  measure(width: width, body + mark).height <= measure(width: width, body).height + 0.01pt",
      ")",
      "#let tabtibble-topic-plain(..cell) = cell.pos().last()",
      "#let tabtibble-topic-word-width(words, cell: false) = if cell { measure(stack(..words)).width } else {",
      "  measure(table(",
      "    columns: 1, inset: 0pt, table.header(table.cell(inset: 0pt)[]), table.cell(inset: 0pt, stack(..words)),",
      "  )).width",
      "}",
      "#let tabtibble-topic-names = (\"Part\", \"Sub\\\"ject\\\\\",)"
    )
  )
  # No mark, and no other difference.
  expect_identical(.typst_topic_shared_defs("", "Part")[[1]], "#let tabtibble-topic-continued = []")
  expect_identical(.typst_topic_shared_defs("", "Part")[2:10], .typst_topic_shared_defs("(continued)", "Part")[2:10])
  expect_identical(.typst_topic_shared_defs("", "Part")[[11]], "#let tabtibble-topic-names = (\"Part\",)")
})

test_that("the Typst functions of a topic column shown as a column are exactly these", {
  expect_identical(
    .typst_topic_column_defs(c("([P1], [P2],)", "([S1],)"), c("([P1],)", "()")),
    c(
      "#let tabtibble-topic-where = \"\"",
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
  )
  # A caption names the table in the messages; nothing else changes.
  named <- .typst_topic_column_defs("([P1],)", "()", caption = "Listing \"one\"")
  plain <- .typst_topic_column_defs("([P1],)", "()")
  expect_identical(named[[1]], "#let tabtibble-topic-where = \"in the table \\\"Listing \\\"one\\\"\\\", \"")
  expect_identical(plain[[1]], "#let tabtibble-topic-where = \"\"")
  expect_identical(named[-1], plain[-1])
})

test_that("the Typst functions of the heading line's mark are exactly these", {
  expect_identical(
    .typst_topic_line_defs(),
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
  )
  # The table removes its own entry after its last row.
  expect_identical(
    .typst_topic_line_done(),
    "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))"
  )
})

test_that("the Typst functions that measure a table's width from its cells are exactly these", {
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

test_that("the function that builds a table in a form is written with the table's columns", {
  # Two topic columns; three data columns, the first of which labels its
  # rows, with widths and alignments of their own.
  expect_identical(
    .typst_topic_builder(2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 1L, c("[*Parameter*]", "[*n*]", "[*Value*]")),
    c(
      "#let tabtibble-topic-table(form, first, more, head, line) = {",
      "  let cells = ()",
      "  let group = 0",
      "  for (number, row) in tabtibble-topic-rows.enumerate(start: 1) {",
      "    let (start, topics, data) = row",
      "    if start <= form {",
      "      group += 1",
      "      cells.push(table.header(level: 2, table.cell(colspan: 5 - form, align: left, line(group, strong(",
      "        range(form).map(level => tabtibble-topic-pieces.at(level).at(topics.at(level))).join([, ]),",
      "      )))))",
      "    }",
      "    for level in range(form, 2) {",
      "      let value = tabtibble-topic-values.at(level).at(topics.at(level))",
      "      cells.push(if start <= level + 1 { first(number, level + 1, value) } else { more(number, level + 1, value) })",
      "    }",
      "    for cell in data { cells.push(cell) }",
      "  }",
      "  table(",
      "    columns: (auto,) * (2 - form) + (3cm, auto, 2fr,),",
      "    align: (left,) * (2 - form) + (left, center, right,),",
      "    table.vline(x: 3 - form),",
      "    table.header(",
      "      repeat: true,",
      "      ..range(form, 2).map(level => head(level + 1, tabtibble-topic-heads.at(level))),",
      "      [*Parameter*], [*n*], [*Value*],",
      "      table.hline(),",
      "    ),",
      "    ..cells,",
      "    table.hline(),",
      "  )",
      "}"
    )
  )
  # No row-header column: no vertical rule, and nothing else differs.
  with_rule <- .typst_topic_builder(2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 1L, c("[*Parameter*]", "[*n*]", "[*Value*]"))
  expect_identical(
    .typst_topic_builder(2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 0L, c("[*Parameter*]", "[*n*]", "[*Value*]")),
    with_rule[with_rule != "    table.vline(x: 3 - form),"]
  )
  # Every column a topic column: no data track, alignment or header cell.
  only_topics <- .typst_topic_builder(2L, "(auto,) * 0", character(0), 0L, character(0))
  expect_identical(
    only_topics[c(8, 18:25)],
    c(
      "      cells.push(table.header(level: 2, table.cell(colspan: 2 - form, align: left, line(group, strong(",
      "  table(",
      "    columns: (auto,) * (2 - form) + (auto,) * 0,",
      "    align: (left,) * (2 - form) + (),",
      "    table.header(",
      "      repeat: true,",
      "      ..range(form, 2).map(level => head(level + 1, tabtibble-topic-heads.at(level))),",
      "      table.hline(),",
      "    ),"
    )
  )
})

test_that("the call of a table tells it its rows, measures it for its marks, and says which form it has", {
  # Topic columns and a heading line, with a mark, in a table that asks for
  # room: measured with the functions that only ask for the room, then told
  # which rows start a page and written with the real ones.
  expect_identical(
    .typst_topic_call(1L, 3L, marked_lines = TRUE, asks = TRUE, rows = 12L, asked = c("header", "column", "column"), caption = "Listing 1"),
    c(
      "#layout(size => context {",
      "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
      "    1,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-claim,",
      "    tabtibble-topic-line-claim,",
      "  )) + 0.01pt <= size.width",
      "  let id = here()",
      "  let starts = tabtibble-topic-starts(id, 12)",
      "  [#metadata((caption: \"Listing 1\", asked: (\"header\", \"column\", \"column\",), heading: tabtibble-topic-names.slice(0, 1), columns: tabtibble-topic-names.slice(1)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    1,",
      "    tabtibble-topic-first.with(id, 2),",
      "    tabtibble-topic-more.with(id, starts, 2),",
      "    tabtibble-topic-head.with(claim: claim),",
      "    tabtibble-topic-line.with(id, claim: claim),",
      "  )",
      "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "})"
    )
  )
  # Every topic column a column, in a table that asks for no room: only
  # told its rows. A heading line there is none of has no function.
  expect_identical(
    .typst_topic_call(0L, 2L, marked_lines = TRUE, asks = FALSE, rows = 7L, asked = c("column", "column")),
    c(
      "#context {",
      "  let id = here()",
      "  let starts = tabtibble-topic-starts(id, 7)",
      "  [#metadata((caption: none, asked: (\"column\", \"column\",), heading: tabtibble-topic-names.slice(0, 0), columns: tabtibble-topic-names.slice(0)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    0,",
      "    tabtibble-topic-first.with(id, 1),",
      "    tabtibble-topic-more.with(id, starts, 1),",
      "    tabtibble-topic-head,",
      "    tabtibble-topic-plain,",
      "  )",
      "}"
    )
  )
  # Every topic column in the heading line: no rows to be told about. The
  # context names the table for its marked lines' entry in their state.
  expect_identical(
    .typst_topic_call(2L, 2L, marked_lines = TRUE, asks = TRUE, rows = 7L, asked = c("header", "header")),
    c(
      "#layout(size => context {",
      "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
      "    2,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-line-claim,",
      "  )) + 0.01pt <= size.width",
      "  let id = here()",
      "  [#metadata((caption: none, asked: (\"header\", \"header\",), heading: tabtibble-topic-names.slice(0, 2), columns: tabtibble-topic-names.slice(2)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    2,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-line.with(id, claim: claim),",
      "  )",
      "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "})"
    )
  )
  # And without a mark, or without asking: the table as it is.
  expect_identical(
    .typst_topic_call(2L, 2L, marked_lines = FALSE, asks = FALSE, rows = 7L, asked = c("header", "header")),
    c(
      "#{",
      "  [#metadata((caption: none, asked: (\"header\", \"header\",), heading: tabtibble-topic-names.slice(0, 2), columns: tabtibble-topic-names.slice(2)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    2,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "  )",
      "}"
    )
  )
  expect_identical(
    .typst_topic_call(2L, 2L, marked_lines = TRUE, asks = FALSE, rows = 7L, asked = c("header", "header")),
    c(
      "#context {",
      "  let id = here()",
      "  [#metadata((caption: none, asked: (\"header\", \"header\",), heading: tabtibble-topic-names.slice(0, 2), columns: tabtibble-topic-names.slice(2)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    2,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-line.with(id),",
      "  )",
      "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "}"
    )
  )
})

test_that("a table says what it is and which form it has in one element of metadata", {
  expect_identical(
    .typst_topic_record("1", c("header", "column"), "A \"quoted\" \\ caption"),
    paste0(
      "  [#metadata((caption: \"A \\\"quoted\\\" \\\\ caption\", asked: (\"header\", \"column\",),",
      " heading: tabtibble-topic-names.slice(0, 1), columns: tabtibble-topic-names.slice(1)))<tabtibble-topic-form>]"
    )
  )
  # No caption.
  expect_identical(
    .typst_topic_record("0", "column"),
    paste0(
      "  [#metadata((caption: none, asked: (\"column\",),",
      " heading: tabtibble-topic-names.slice(0, 0), columns: tabtibble-topic-names.slice(0)))<tabtibble-topic-form>]"
    )
  )
})

test_that(".typst_array writes items as a Typst array, and none as an empty one", {
  expect_identical(.typst_array(c("[a]", "[b]")), "([a], [b],)")
  expect_identical(.typst_array("left"), "(left,)")
  # Each item, also where two are the same.
  expect_identical(.typst_array(c(0L, 0L, 3L)), "(0, 0, 3,)")
  expect_identical(.typst_array(character(0)), "()")
})

test_that(".typst_topic_distinct gives a column's values once, and each row's place among them", {
  expect_identical(
    .typst_topic_distinct(c("S1", "S1", "S2", "S1"), c(FALSE, FALSE, FALSE, FALSE)),
    list(index = c(0L, 0L, 1L, 0L), text = c("S1", "S2"), missing = c(FALSE, FALSE))
  )
  # A missing value and an empty one are shown the same in a cell, and are
  # two values.
  expect_identical(
    .typst_topic_distinct(c("", "", "S1", ""), c(TRUE, FALSE, FALSE, TRUE)),
    list(index = c(0L, 1L, 2L, 0L), text = c("", "", "S1"), missing = c(TRUE, FALSE, FALSE))
  )
  expect_identical(.typst_topic_distinct(character(0), logical(0)), list(index = integer(0), text = character(0), missing = logical(0)))
})

test_that(".typst_topic_pieces writes a value with nothing to show as (blank), or (missing)", {
  expect_identical(.typst_topic_pieces("Part", c("A", "", " ", " "), labels = FALSE), c("A", "(blank)", "(blank)", "(blank)"))
  expect_identical(
    .typst_topic_pieces("Part", c("A", "", ""), labels = TRUE, missing = c(FALSE, FALSE, TRUE)),
    c("Part: A", "Part: (blank)", "Part: (missing)")
  )
  expect_identical(.typst_topic_pieces("Part", character(0), labels = TRUE), character(0))
})

test_that(".typst_topic_data writes the header cells, the distinct values and the rows", {
  expect_identical(
    .typst_topic_data(
      heads = c("[*Part*]", "[*Subject*]"),
      values = c("()", "([S1], [S2],)"),
      pieces = c("([Part: A],)", "()"),
      start = c(1L, 3L, 2L),
      index = matrix(c(0L, 0L, 0L, 0L, 0L, 1L), nrow = 3),
      cells = c("([1], [a],)", "([2], [b],)", "()")
    ),
    c(
      "#let tabtibble-topic-heads = ([*Part*], [*Subject*],)",
      "#let tabtibble-topic-values = (",
      "  (),",
      "  ([S1], [S2],),",
      ")",
      "#let tabtibble-topic-pieces = (",
      "  ([Part: A],),",
      "  (),",
      ")",
      "#let tabtibble-topic-rows = (",
      "  (1, (0, 0,), ([1], [a],)),",
      "  (3, (0, 0,), ([2], [b],)),",
      "  (2, (0, 1,), ()),",
      ")"
    )
  )
})

test_that(".typst_topic_words lists each word once, splitting where Typst can break a line", {
  expect_identical(.typst_topic_words(c("S 1", "S 1", "S2")), "([S], [1], [S2],)")
  expect_identical(.typst_topic_words("(more to\tcome)"), "([(more], [to], [come)],)")
  # A no-break space keeps its words together, as it does in Typst.
  expect_identical(.typst_topic_words("10 mg fasted"), "([10 mg], [fasted],)")
  # No words at all (no texts, or only empty ones): an empty array.
  expect_identical(.typst_topic_words(character(0)), "()")
  expect_identical(.typst_topic_words(c("", " ")), "()")
})

test_that(".typst_strong_word_array lists each word once, written strong", {
  expect_identical(.typst_strong_word_array(c("Dose group", "Dose")), "([*Dose*], [*group*],)")
  # No words at all: an empty array, as for a column named only with spaces.
  expect_identical(.typst_strong_word_array(c("", " ")), "()")
  expect_identical(.typst_header_words(c("Dose group", " ")), c("([*Dose*], [*group*],)", "()"))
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
    .typst_topic_repeat_values(c("", "", " ", " ", " ", " ", "x", "x"), rep(c(TRUE, FALSE), 4)),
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

test_that("render_typst_table writes a table with topic columns as its functions, its data, its builder and its call", {
  d <- data.frame(
    subject = c("S1", "S1", "S1", "S1", "S2"),
    analyte = c("X", "X", "X", "Y", "X"),
    time    = c(0, 1, 2, 0, 0),
    value   = c(1.5, 2.5, 3.5, 4.5, 5.5)
  )
  out <- capture.output(render_typst_table(d, topic_cols = c("subject", "analyte")))
  parts <- typst_parts(out)
  expect_identical(parts$fence, c("```{=typst}", "```"))
  # Both columns have a group of more than one row: the values that can be
  # repeated are S1, and X (in its group of three rows). The table has a
  # mark and such values, so it asks for room for the marks.
  expect_identical(
    parts$defs,
    c(
      .typst_topic_shared_defs("(continued)", c("subject", "analyte")),
      .typst_topic_column_defs(c("([S1], [S2],)", "([X], [Y],)"), c("([S1],)", "([X],)")),
      .typst_topic_width_defs()
    )
  )
  # A row has the level of the outermost topic column whose group it starts
  # (3 for none of the two), the places of its topic values among their
  # column's distinct values, and its data cells. Subject S1 has four rows
  # and S2 one; analyte X of S1 has three, then Y and X one each.
  expect_identical(
    parts$data,
    c(
      "#let tabtibble-topic-heads = ([*subject*], [*analyte*],)",
      "#let tabtibble-topic-values = (",
      "  ([S1], [S2],),",
      "  ([X], [Y],),",
      ")",
      "#let tabtibble-topic-pieces = (",
      "  (),",
      "  (),",
      ")",
      "#let tabtibble-topic-rows = (",
      "  (1, (0, 0,), ([0], [1.5],)),",
      "  (3, (0, 0,), ([1], [2.5],)),",
      "  (3, (0, 0,), ([2], [3.5],)),",
      "  (2, (0, 1,), ([0], [4.5],)),",
      "  (1, (1, 0,), ([0], [5.5],)),",
      ")"
    )
  )
  expect_identical(parts$builder, .typst_topic_builder(2L, "(auto,) * 2", c("right", "right"), 0L, c("[*time*]", "[*value*]")))
  expect_identical(
    parts$call,
    .typst_topic_call(0L, 2L, marked_lines = FALSE, asks = TRUE, rows = 5L, asked = c("column", "column"))
  )
  # "column" is the default layout, and it does not read the topic labels:
  # the column header names each topic column.
  attr(d, "tabtibble_topic_layout") <- "column"
  attr(d, "tabtibble_topic_labels") <- TRUE
  expect_identical(capture.output(render_typst_table(d, topic_cols = c("subject", "analyte"))), out)
})

test_that("render_typst_table writes the column topic layout for one row, no rows, a missing value, and only topic columns", {
  # One row: no cell can be repeated, so the table asks for no room.
  one <- typst_parts(capture.output(render_typst_table(data.frame(subject = "S1", value = 1), topic_cols = "subject")))
  expect_identical(
    one$defs,
    c(.typst_topic_shared_defs("(continued)", "subject"), .typst_topic_column_defs("([S1],)", "()"))
  )
  expect_identical(one$data[c(3, 9)], c("  ([S1],),", "  (1, (0,), ([1],)),"))
  expect_identical(one$call, .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 1L, asked = "column"))
  # Without rows there is no group to show, so the table is a plain one.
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
  missing_value <- typst_parts(capture.output(
    render_typst_table(data.frame(subject = c(NA, NA), value = 1:2), topic_cols = "subject")
  ))
  expect_identical(
    missing_value$defs,
    c(.typst_topic_shared_defs("(continued)", "subject"), .typst_topic_column_defs("()", "()"))
  )
  expect_identical(missing_value$data[c(3, 9:10)], c("  ([],),", "  (1, (0,), ([1],)),", "  (2, (0,), ([2],)),"))
  expect_identical(
    missing_value$call,
    .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 2L, asked = "column")
  )
  # Every column a topic column: rows without data cells.
  only_topics <- typst_parts(capture.output(
    render_typst_table(data.frame(part = c("A", "A"), subject = c("S1", "S2")), topic_cols = c("part", "subject"))
  ))
  expect_identical(only_topics$data[11:12], c("  (1, (0, 0,), ()),", "  (2, (0, 1,), ()),"))
  expect_identical(only_topics$builder, .typst_topic_builder(2L, "(auto,) * 0", character(0), 0L, character(0)))
  expect_identical(
    only_topics$call,
    .typst_topic_call(0L, 2L, marked_lines = FALSE, asks = TRUE, rows = 2L, asked = c("column", "column"))
  )
})

test_that("render_typst_table marks a repeated value in a topic column: by default, with another mark, with none", {
  d <- data.frame(subject = c("S1", "S1", "S2"), value = 1:3)
  default <- capture.output(render_typst_table(d, topic_cols = "subject"))
  parts <- typst_parts(default)
  # The mark, and the value that can be repeated, which a table with room
  # for it is wide enough for with the mark.
  expect_identical(
    parts$defs,
    c(
      .typst_topic_shared_defs("(continued)", "subject"),
      .typst_topic_column_defs("([S1], [S2],)", "([S1],)"),
      .typst_topic_width_defs()
    )
  )
  expect_identical(parts$call, .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = TRUE, rows = 3L, asked = "column"))
  # Another mark changes its definition, and nothing else.
  attr(d, "tabtibble_topic_continued") <- "(more to come)"
  custom <- capture.output(render_typst_table(d, topic_cols = "subject"))
  expect_identical(custom[2], "#let tabtibble-topic-continued = [ (more to come)]")
  expect_identical(custom[-2], default[-2])
  # No mark: a repeated value is the value alone, and the table has no room
  # to ask for: it is only told which of its rows start a page.
  attr(d, "tabtibble_topic_continued") <- ""
  none <- typst_parts(capture.output(render_typst_table(d, topic_cols = "subject")))
  expect_identical(none$defs, c(.typst_topic_shared_defs("", "subject"), .typst_topic_column_defs("([S1], [S2],)", "()")))
  expect_identical(none$data, parts$data)
  expect_identical(none$builder, parts$builder)
  expect_identical(none$call, .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 3L, asked = "column"))
})

test_that("render_typst_table asks for room for the marks only where every column's width is its content's or a length", {
  d <- data.frame(subject = c("S1", "S1", "S2"), time = c("a", "b", "c"), value = 1:3)
  asking <- .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = TRUE, rows = 3L, asked = "column")
  told <- .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 3L, asked = "column")
  for (widths in list(NULL, c("auto", "3cm"), c(time = "2.5em", value = ".5in"), c("12pt", "30mm"))) {
    attr(d, "tabtibble_widths") <- widths
    parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = "subject")))
    expect_identical(parts$call, asking)
    expect_identical(sum(parts$defs == "#let tabtibble-topic-width(whole) = {"), 1L)
    expect_identical(sum(parts$defs == "  ([S1],),"), 1L)
  }
  # A share of the table's width has no width to measure: the table is only
  # told its rows, and has no value to be wide enough for.
  for (widths in list(c("1fr", "auto"), c("auto", "40%"), c(time = "2cm", value = "2.5fr"))) {
    attr(d, "tabtibble_widths") <- widths
    parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = "subject")))
    expect_identical(parts$call, told)
    expect_false(any(grepl("tabtibble-topic-width", parts$defs, fixed = TRUE)))
    expect_identical(parts$defs, c(.typst_topic_shared_defs("(continued)", "subject"), .typst_topic_column_defs("([S1], [S2],)", "()")))
  }
  # The heading line the same.
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_widths") <- NULL
  expect_identical(
    typst_parts(capture.output(render_typst_table(d, topic_cols = "subject")))$call,
    .typst_topic_call(1L, 1L, marked_lines = TRUE, asks = TRUE, rows = 3L, asked = "header")
  )
  attr(d, "tabtibble_widths") <- c("1fr", "auto")
  expect_identical(
    typst_parts(capture.output(render_typst_table(d, topic_cols = "subject")))$call,
    .typst_topic_call(1L, 1L, marked_lines = TRUE, asks = FALSE, rows = 3L, asked = "header")
  )
})

test_that("render_typst_table marks a repeated heading line: by default, with another mark, with none", {
  d <- data.frame(Part = c("P1", "P1", "P2"), value = 1:3)
  attr(d, "tabtibble_topic_layout") <- "header"
  default <- capture.output(render_typst_table(d, topic_cols = "Part"))
  parts <- typst_parts(default)
  # No topic column is a column, so the functions are those of the mark and
  # of the heading line, and the values are written as a line shows them.
  expect_identical(
    parts$defs,
    c(.typst_topic_shared_defs("(continued)", "Part"), .typst_topic_line_defs(), .typst_topic_width_defs())
  )
  expect_identical(
    parts$data,
    c(
      "#let tabtibble-topic-heads = ([*Part*],)",
      "#let tabtibble-topic-values = (",
      "  (),",
      ")",
      "#let tabtibble-topic-pieces = (",
      "  ([P1], [P2],),",
      ")",
      "#let tabtibble-topic-rows = (",
      "  (1, (0,), ([1],)),",
      "  (2, (0,), ([2],)),",
      "  (1, (1,), ([3],)),",
      ")"
    )
  )
  expect_identical(parts$builder, .typst_topic_builder(1L, "(auto,) * 1", "right", 0L, "[*value*]"))
  expect_identical(parts$call, .typst_topic_call(1L, 1L, marked_lines = TRUE, asks = TRUE, rows = 3L, asked = "header"))
  attr(d, "tabtibble_topic_continued") <- "(cont.)"
  custom <- capture.output(render_typst_table(d, topic_cols = "Part"))
  expect_identical(custom[2], "#let tabtibble-topic-continued = [ (cont.)]")
  expect_identical(custom[-2], default[-2])
  # No mark: the heading line is its text alone, which Typst repeats as it
  # is, and there is no function of its mark.
  attr(d, "tabtibble_topic_continued") <- ""
  none <- typst_parts(capture.output(render_typst_table(d, topic_cols = "Part")))
  expect_identical(none$defs, .typst_topic_shared_defs("", "Part"))
  expect_identical(none$data, parts$data)
  expect_identical(none$call, .typst_topic_call(1L, 1L, marked_lines = FALSE, asks = FALSE, rows = 3L, asked = "header"))
})

test_that("render_typst_table writes a mixed layout as the form with its outermost topic columns in the heading line", {
  d <- data.frame(
    Part = c("P1", "P1", "P1", "P2"),
    Treatment = c("10 mg", "10 mg", "20 mg", "10 mg"),
    Subject = c("S1", "S1", "S1", NA),
    Parameter = c("cmax", "tmax", "cmax", "cmax"),
    value = 1:4
  )
  attr(d, "tabtibble_topic_layout") <- c("header", "column", "column")
  attr(d, "tabtibble_topic_labels") <- TRUE
  attr(d, "tabtibble_header_cols") <- 1
  attr(d, "tabtibble_widths") <- c(Parameter = "3cm", value = "auto")
  topics <- c("Part", "Treatment", "Subject")
  parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = topics)))
  # The words and the repeatable values are those of the topic columns that
  # are columns; the column in the heading line has none.
  expect_identical(
    parts$defs,
    c(
      .typst_topic_shared_defs("(continued)", topics),
      .typst_topic_column_defs(c("()", "([10], [mg], [20],)", "([S1],)"), c("()", "([10 mg],)", "([S1],)")),
      .typst_topic_line_defs(),
      .typst_topic_width_defs()
    )
  )
  # The part is written as a heading line shows it, with its column's name;
  # the others as their cells show them, the missing subject as an empty
  # cell. A row starts a part (1), a treatment (2), a subject (3) or
  # nothing (4): the last one starts a part although its treatment is that
  # of the row above it.
  expect_identical(
    parts$data,
    c(
      "#let tabtibble-topic-heads = ([*Part*], [*Treatment*], [*Subject*],)",
      "#let tabtibble-topic-values = (",
      "  (),",
      "  ([10 mg], [20 mg],),",
      "  ([S1], [],),",
      ")",
      "#let tabtibble-topic-pieces = (",
      "  ([Part: P1], [Part: P2],),",
      "  (),",
      "  (),",
      ")",
      "#let tabtibble-topic-rows = (",
      "  (1, (0, 0, 0,), ([cmax], [1],)),",
      "  (4, (0, 0, 0,), ([tmax], [2],)),",
      "  (2, (0, 1, 0,), ([cmax], [3],)),",
      "  (1, (1, 0, 1,), ([cmax], [4],)),",
      ")"
    )
  )
  # The widths, the alignment and the row-header rule are those of the data
  # columns: the builder counts them after the topic columns of the form.
  expect_identical(
    parts$builder,
    .typst_topic_builder(3L, "(3cm, auto,)", c("left", "right"), 1L, c("[*Parameter*]", "[*value*]"))
  )
  expect_identical(
    parts$call,
    .typst_topic_call(1L, 3L, marked_lines = TRUE, asks = TRUE, rows = 4L, asked = c("header", "column", "column"))
  )
  # Named by topic column, in any order, it is the same table.
  attr(d, "tabtibble_topic_layout") <- c(Subject = "column", Part = "header", Treatment = "column")
  expect_identical(typst_parts(capture.output(render_typst_table(d, topic_cols = topics))), parts)
  # Two topic columns in the heading line: their values as the line shows
  # them, and the form 2.
  attr(d, "tabtibble_topic_layout") <- c("header", "header", "column")
  attr(d, "tabtibble_topic_continued") <- ""
  two <- typst_parts(capture.output(render_typst_table(d, topic_cols = topics)))
  expect_identical(
    two$data[2:11],
    c(
      "#let tabtibble-topic-values = (",
      "  (),",
      "  (),",
      "  ([S1], [],),",
      ")",
      "#let tabtibble-topic-pieces = (",
      "  ([Part: P1], [Part: P2],),",
      "  ([Treatment: 10 mg], [Treatment: 20 mg],),",
      "  (),",
      ")"
    )
  )
  expect_identical(
    two$call,
    .typst_topic_call(2L, 3L, marked_lines = FALSE, asks = FALSE, rows = 4L, asked = c("header", "header", "column"))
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
  parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = c("part", "subject"))))
  expect_identical(parts$data[10:12], c("#let tabtibble-topic-rows = (", "  (1, (0, 0,), ()),", ")"))
  expect_identical(
    parts$call,
    .typst_topic_call(1L, 2L, marked_lines = FALSE, asks = FALSE, rows = 1L, asked = c("header", "column"))
  )
})

test_that("render_typst_table writes the values of a heading line with their column's name, or as (blank) and (missing)", {
  d <- data.frame(Part = c("A", "A", "A", "B"), Subject = c("", NA, "S_1", "S_1"), value = 1:4)
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_continued") <- ""
  parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = c("Part", "Subject"))))
  # A missing and an empty value are two values, and read differently. A
  # row is a group's first also where only the outer value changes.
  expect_identical(
    parts$data[6:15],
    c(
      "#let tabtibble-topic-pieces = (",
      "  ([A], [B],),",
      "  ([(blank)], [(missing)], [S\\_1],),",
      ")",
      "#let tabtibble-topic-rows = (",
      "  (1, (0, 0,), ([1],)),",
      "  (2, (0, 1,), ([2],)),",
      "  (2, (0, 2,), ([3],)),",
      "  (1, (1, 2,), ([4],)),",
      ")"
    )
  )
  attr(d, "tabtibble_topic_labels") <- TRUE
  labelled <- typst_parts(capture.output(render_typst_table(d, topic_cols = c("Part", "Subject"))))
  expect_identical(
    labelled$data[7:8],
    c("  ([Part: A], [Part: B],),", "  ([Subject: (blank)], [Subject: (missing)], [Subject: S\\_1],),")
  )
  expect_identical(labelled$data[-(7:8)], parts$data[-(7:8)])
})

test_that("render_typst_table escapes Typst-significant characters in cell and topic text, and in column names", {
  d <- data.frame(`Sub_ject` = c("S1*", "S1*"), `AUC*` = c("a_b", "c"), `Cmax#1` = 1:2, check.names = FALSE)
  parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = "Sub_ject")))
  expect_identical(parts$data[c(1, 3, 9)], c("#let tabtibble-topic-heads = ([*Sub\\_ject*],)", "  ([S1\\*],),", "  (1, (0,), ([a\\_b], [1],)),"))
  expect_identical(parts$builder, .typst_topic_builder(1L, "(auto,) * 2", c("left", "right"), 0L, c("[*AUC\\**]", "[*Cmax\\#1*]")))
  # In a heading line, with its column's name.
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_labels") <- TRUE
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(
    typst_parts(capture.output(render_typst_table(d, topic_cols = "Sub_ject")))$data[6],
    "  ([Sub\\_ject: S1\\*],),"
  )
  # The name and the caption in the error messages, and in what the table
  # says of itself, are Typst strings, escaped as such.
  d_quote <- data.frame(`Sub"ject\\` = "S1", value = 1, check.names = FALSE)
  out <- capture.output(render_typst_table(d_quote, topic_cols = "Sub\"ject\\", caption = "A \"quoted\" \\ caption"))
  expect_identical(
    out[12:13],
    c(
      "#let tabtibble-topic-names = (\"Sub\\\"ject\\\\\",)",
      "#let tabtibble-topic-where = \"in the table \\\"A \\\"quoted\\\" \\\\ caption\\\", \""
    )
  )
  expect_identical(
    typst_parts(out)$call[[4]],
    .typst_topic_record("0", "column", "A \"quoted\" \\ caption")
  )
})

test_that("render_typst_table writes the minus of a numeric column, a topic column among them", {
  d <- data.frame(dose = c(-1.5, -1.5), label = c("-1.5", "a-b"), change = c(-2L, 3L))
  attr(d, "tabtibble_topic_continued") <- ""
  parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = "dose")))
  expect_identical(
    parts$data[c(3, 9:10)],
    c(
      "  ([\\u{2212}1.5],),",
      "  (1, (0,), ([\\-1.5], [\\u{2212}2],)),",
      "  (2, (0,), ([a\\-b], [3],)),"
    )
  )
  # The word the column must be wide enough for is the number as shown.
  expect_identical(sum(parts$defs == "  ([\\u{2212}1.5],),"), 1L)
  attr(d, "tabtibble_topic_layout") <- "header"
  expect_identical(typst_parts(capture.output(render_typst_table(d, topic_cols = "dose")))$data[6], "  ([\\u{2212}1.5],),")
})

test_that("render_typst_table writes tabtibble_typst_raw columns as given, in a table with topic columns too", {
  d <- data.frame(subject = c("S1", "S1"), Parameter = c("r_sq", "k"), Name = c("$r^2$", "$k$"))
  attr(d, "tabtibble_typst_raw") <- "Name"
  parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = "subject")))
  expect_identical(parts$data[9:10], c("  (1, (0,), ([r\\_sq], [$r^2$],)),", "  (2, (0,), ([k], [$k$],)),"))
})

test_that("the typst backend is given the table's caption, to name the table in a refusal and in what it says of itself", {
  d <- data.frame(subject = c("S1", "S1"), value = 1:2)
  with_tabtibble_render_mode("quarto", with_tabtibble_backend("typst", {
    out <- capture.output(render_backend_table(d, topic_cols = "subject", caption = "Listing of things"))
    expect_identical(out[13], "#let tabtibble-topic-where = \"in the table \\\"Listing of things\\\", \"")
    expect_identical(sum(typst_parts(out)$call == .typst_topic_record("0", "column", "Listing of things")), 1L)
    # The caption is not written with the table: Quarto's wrapper has it.
    expect_identical(sum(grepl("Listing of things", out, fixed = TRUE)), 2L)
    # Without a caption the messages name no table.
    plain <- capture.output(render_backend_table(d, topic_cols = "subject"))
    expect_identical(plain[13], "#let tabtibble-topic-where = \"\"")
    expect_identical(sum(typst_parts(plain)$call == .typst_topic_record("0", "column")), 1L)
  }))
})

test_that("the Typst functions that find the form of an \"auto\" table are exactly these", {
  # Three topic columns, of which two can be in the heading line.
  expect_identical(
    .typst_topic_auto_defs(3L, 2L),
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
      "      ..if column < 3 - form {",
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
      "  while form < 2 and not tabtibble-topic-form-fits(form, avail) { form += 1 }",
      "  form",
      "}"
    )
  )
})

test_that("the call of an \"auto\" table finds its form first, and then tells, measures and writes it in that form", {
  expect_identical(
    .typst_topic_auto_call(marked_lines = TRUE, asks = TRUE, rows = 12L, caption = "Listing 1"),
    c(
      "#layout(size => context {",
      "  let form = tabtibble-topic-fitting(size.width)",
      "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
      "    form,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-claim,",
      "    tabtibble-topic-line-claim,",
      "  )) + 0.01pt <= size.width",
      "  let id = here()",
      "  let starts = tabtibble-topic-starts(id, 12)",
      "  [#metadata((caption: \"Listing 1\", asked: (\"auto\",), heading: tabtibble-topic-names.slice(0, form), columns: tabtibble-topic-names.slice(form)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    form,",
      "    tabtibble-topic-first.with(id, form + 1),",
      "    tabtibble-topic-more.with(id, starts, form + 1),",
      "    tabtibble-topic-head.with(claim: claim),",
      "    tabtibble-topic-line.with(id, claim: claim),",
      "  )",
      "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "})"
    )
  )
  # No mark, and so no room to ask for and no function for the heading
  # line's mark.
  expect_identical(
    .typst_topic_auto_call(marked_lines = FALSE, asks = FALSE, rows = 7L),
    c(
      "#layout(size => context {",
      "  let form = tabtibble-topic-fitting(size.width)",
      "  let id = here()",
      "  let starts = tabtibble-topic-starts(id, 7)",
      "  [#metadata((caption: none, asked: (\"auto\",), heading: tabtibble-topic-names.slice(0, form), columns: tabtibble-topic-names.slice(form)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    form,",
      "    tabtibble-topic-first.with(id, form + 1),",
      "    tabtibble-topic-more.with(id, starts, form + 1),",
      "    tabtibble-topic-head,",
      "    tabtibble-topic-plain,",
      "  )",
      "})"
    )
  )
})

test_that("\"auto\" is a layout for all the topic columns of a table", {
  topics <- c("Part", "Treatment", "Subject")
  expect_identical(resolve_typst_topic_layout("auto", topics), c("auto", "auto", "auto"))
  expect_identical(resolve_typst_topic_layout("auto", "Subject"), "auto")
  # Said for each of them, it is the same.
  expect_identical(resolve_typst_topic_layout(c("auto", "auto", "auto"), topics), c("auto", "auto", "auto"))
  expect_identical(
    resolve_typst_topic_layout(c(Subject = "auto", Part = "auto", Treatment = "auto"), topics),
    c("auto", "auto", "auto")
  )
  # With another layout for some of the topic columns it is refused.
  for (mixed in list(c("auto", "column", "column"), c("header", "auto", "auto"), c(Part = "header", Treatment = "column", Subject = "auto"))) {
    expect_error(
      resolve_typst_topic_layout(mixed, topics),
      regexp = "has \"auto\" for some topic columns and \"column\" or \"header\" for others: \"auto\" is for all the topic columns"
    )
  }
  d <- data.frame(Part = "A", Subject = "S1", value = 1)
  attr(d, "tabtibble_topic_layout") <- c("auto", "header")
  expect_error(render_typst_table(d, topic_cols = c("Part", "Subject")), regexp = "Give it alone")
})

test_that("render_typst_table writes an \"auto\" table with what every form of it needs", {
  d <- data.frame(
    Part = c("P1", "P1", "P1", "P2"),
    Subject = c("S1", "S1", NA, "S1"),
    Parameter = c("cmax", "tmax", "cmax", "cmax"),
    value = 1:4
  )
  attr(d, "tabtibble_topic_layout") <- "auto"
  attr(d, "tabtibble_topic_labels") <- TRUE
  topics <- c("Part", "Subject")
  parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = topics, caption = "Listing 1")))
  # Either topic column can be a column or in the heading line: the words
  # and the repeatable values of both, the functions of the columns, of the
  # heading line's mark and of the width, which finding the form reads the
  # table's cells with.
  expect_identical(
    parts$defs,
    c(
      .typst_topic_shared_defs("(continued)", topics),
      .typst_topic_column_defs(c("([P1], [P2],)", "([S1],)"), c("([P1],)", "([S1],)"), caption = "Listing 1"),
      .typst_topic_line_defs(),
      .typst_topic_width_defs()
    )
  )
  # The values as a cell shows them and as a heading line does, for both.
  expect_identical(
    parts$data,
    c(
      "#let tabtibble-topic-heads = ([*Part*], [*Subject*],)",
      "#let tabtibble-topic-values = (",
      "  ([P1], [P2],),",
      "  ([S1], [],),",
      ")",
      "#let tabtibble-topic-pieces = (",
      "  ([Part: P1], [Part: P2],),",
      "  ([Subject: S1], [Subject: (missing)],),",
      ")",
      "#let tabtibble-topic-rows = (",
      "  (1, (0, 0,), ([cmax], [1],)),",
      "  (3, (0, 0,), ([tmax], [2],)),",
      "  (2, (0, 1,), ([cmax], [3],)),",
      "  (1, (1, 0,), ([cmax], [4],)),",
      ")"
    )
  )
  expect_identical(parts$builder, .typst_topic_builder(2L, "(auto,) * 2", c("left", "right"), 0L, c("[*Parameter*]", "[*value*]")))
  # The functions that find the form come after the function they build the
  # table with, and then the call.
  expect_identical(
    parts$call,
    c(
      .typst_topic_auto_defs(2L, 2L),
      .typst_topic_auto_call(marked_lines = TRUE, asks = TRUE, rows = 4L, caption = "Listing 1")
    )
  )
  # Without a mark, and with a width that is a share of the table's: no
  # function of the mark's, no room to ask for; the width functions stay,
  # for the cells.
  attr(d, "tabtibble_topic_continued") <- ""
  attr(d, "tabtibble_widths") <- c("1fr", "auto")
  plain <- typst_parts(capture.output(render_typst_table(d, topic_cols = topics)))
  expect_identical(
    plain$defs,
    c(
      .typst_topic_shared_defs("", topics),
      .typst_topic_column_defs(c("([P1], [P2],)", "([S1],)"), c("()", "()")),
      .typst_topic_width_defs()
    )
  )
  expect_identical(
    plain$call,
    c(.typst_topic_auto_defs(2L, 2L), .typst_topic_auto_call(marked_lines = FALSE, asks = FALSE, rows = 4L))
  )
  attr(d, "tabtibble_topic_continued") <- NULL
  shared <- typst_parts(capture.output(render_typst_table(d, topic_cols = topics)))
  expect_identical(
    shared$call,
    c(.typst_topic_auto_defs(2L, 2L), .typst_topic_auto_call(marked_lines = TRUE, asks = FALSE, rows = 4L))
  )
})

test_that("an \"auto\" table keeps a column: with only topic columns the innermost one is never in the heading line", {
  d <- data.frame(Part = c("A", "A"), Subject = c("S1", "S2"))
  attr(d, "tabtibble_topic_layout") <- "auto"
  parts <- typst_parts(capture.output(render_typst_table(d, topic_cols = c("Part", "Subject"))))
  # The last form has one topic column in the heading line, of two.
  expect_identical(parts$call[seq_along(.typst_topic_auto_defs(2L, 1L))], .typst_topic_auto_defs(2L, 1L))
  expect_identical(parts$data[6:9], c("#let tabtibble-topic-pieces = (", "  ([A],),", "  (),", ")"))
  # One topic column and nothing else: it stays a column, and the table is
  # written as one that finds its form among the one it has.
  one <- data.frame(Subject = c("S1", "S1"))
  attr(one, "tabtibble_topic_layout") <- "auto"
  parts_one <- typst_parts(capture.output(render_typst_table(one, topic_cols = "Subject")))
  expect_identical(parts_one$call[seq_along(.typst_topic_auto_defs(1L, 0L))], .typst_topic_auto_defs(1L, 0L))
  # Without rows the table is a plain one, with its topic columns as
  # columns.
  expect_identical(
    capture.output(render_typst_table(d[0, ], topic_cols = c("Part", "Subject")))[5],
    "  table.header(repeat: true, [*Part*], [*Subject*], table.hline(),),"
  )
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

test_that(".typst_string quotes a string for Typst code", {
  expect_identical(.typst_string(c("Part", "a \"b\" \\ c")), c("\"Part\"", "\"a \\\"b\\\" \\\\ c\""))
  expect_identical(.typst_string(character(0)), character(0))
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
      regexp = "`tabtibble_topic_layout` must be \"column\" or \"header\", once for all the topic columns or once for each, or \"auto\".",
      fixed = TRUE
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

test_that("emit_typst_figure_rules emits the figure rules as one raw block", {
  out <- capture.output(emit_typst_figure_rules())
  expect_identical(
    out,
    c(
      "```{=typst}",
      "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)",
      "#show figure.caption.where(kind: \"quarto-float-tbl\", position: top): set block(sticky: true)",
      "```",
      ""
    )
  )
})

test_that("knit_print emits the figure rules before the div, only for the typst backend under Quarto", {
  d_tab <- new_tab_tibble(
    tibble::tibble(table = list(data.frame(x = 1)), caption = "x", label = "typ")
  )
  with_tabtibble_render_mode("quarto", with_tabtibble_auto_asis(FALSE, {
    with_tabtibble_backend("typst", {
      out <- capture.output(suppressWarnings(knit_print(d_tab)))
      expect_identical(out[1], "```{=typst}")
      expect_true(any(grepl("breakable: true", out, fixed = TRUE)))
      expect_true(which(grepl("breakable: true", out, fixed = TRUE)) < which(out == "::: {#tbl-typ}"))
      expect_identical(out[2:3], unname(.typst_figure_rules()))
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
  # its automatic width, and one in the heading line takes none: the
  # table's builder puts an automatic track before the data columns' for
  # each topic column that the form has as a column.
  d_topic <- data.frame(subject = "S1", Option = "a", Description = "b")
  attr(d_topic, "tabtibble_widths") <- c("3cm", "2.5fr")
  for (layout in c("column", "header")) {
    attr(d_topic, "tabtibble_topic_layout") <- layout
    builder <- typst_parts(capture.output(render_typst_table(d_topic, topic_cols = "subject")))$builder
    expect_identical(sum(builder == "    columns: (auto,) * (1 - form) + (3cm, 2.5fr,),"), 1L)
  }
  # A table with no rows, which is a plain one, has them written out.
  attr(d_topic, "tabtibble_topic_layout") <- "column"
  expect_identical(capture.output(render_typst_table(d_topic[0, ], topic_cols = "subject"))[3], "  columns: (auto, 3cm, 2.5fr,),")
  attr(d_topic, "tabtibble_topic_layout") <- "header"
  expect_identical(capture.output(render_typst_table(d_topic[0, ], topic_cols = "subject"))[3], "  columns: (3cm, 2.5fr,),")
})

test_that("resolve_typst_widths gives leading columns their automatic width", {
  d <- data.frame(a = 1, b = 2)
  expect_identical(resolve_typst_widths(d, NULL, n_lead = 2L), "4")
  expect_identical(resolve_typst_widths(d, c("1fr", "2cm"), n_lead = 2L), "(auto, auto, 1fr, 2cm,)")
  expect_identical(resolve_typst_widths(d, c("1fr", "2cm"), n_lead = 0L), "(1fr, 2cm,)")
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
    typst_parts(capture.output(render_typst_table(d, topic_cols = "subject")))$data[6],
    "  ([S1],),"
  )
})

test_that("resolve_typst_header_cols says so when every column is a topic column", {
  d <- data.frame(subject = "S1")
  attr(d, "tabtibble_header_cols") <- 1
  expect_error(
    render_typst_table(d, topic_cols = "subject"),
    regexp = "`tabtibble_header_cols` cannot be set on a table whose every column is a topic column"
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
  expect_identical(.typst_topic_pieces("Part", c("\u00a0", "S1"), labels = FALSE), c("(blank)", "S1"))
  expect_identical(resolve_typst_topic_continued(" "), "")
  expect_identical(resolve_typst_topic_continued(" more "), "more")
  expect_null(resolve_typst_caption(" "))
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
