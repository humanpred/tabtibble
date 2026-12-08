test_that("a table's source is its definitions and its call, written as render_typst_table() writes it", {
  d <- data.frame(Part = rep(c("A", "B"), each = 3), Subject = sprintf("S%d", 1:6), x = 1:6)
  for (layout in list(NULL, "header", "auto", c("header", "column"))) {
    for (topics in list(character(0), c("Part", "Subject"))) {
      one <- d
      attr(one, "tabtibble_topic_layout") <- if (length(topics)) layout
      parts <- .typst_table_parts(one, topics, caption = "Listing")
      expect_identical(
        capture.output(render_typst_table(one, topics, caption = "Listing")),
        c("```{=typst}", parts$defs, parts$call, "```")
      )
    }
  }
})

test_that("the facts a page wrapper reads of a table are its forms, columns and words", {
  d <- data.frame(Part = rep(c("A", "B"), each = 3), Subject = sprintf("S%d", 1:6), `x y` = 1:6, check.names = FALSE)
  attr(d, "tabtibble_topic_layout") <- "auto"
  m <- .typst_table_parts(d, c("Part", "Subject"))$member
  expect_identical(m[c("n_topic", "first", "last", "auto", "rows")], list(n_topic = 2L, first = 0L, last = 2L, auto = TRUE, rows = 6L))
  expect_identical(m$topic_cols, c("Part", "Subject"))
  expect_identical(m$data_cols, "x y")
  expect_identical(m$data_words, "([x], [y], [1], [2], [3], [4], [5], [6],)")
  # A layout given is one form; a table whose every column is a topic
  # column keeps the innermost one a column.
  attr(d, "tabtibble_topic_layout") <- c("header", "column")
  expect_identical(.typst_table_parts(d, c("Part", "Subject"))$member[c("first", "last")], list(first = 1L, last = 1L))
  topics_only <- d[1:2]
  attr(topics_only, "tabtibble_topic_layout") <- "auto"
  expect_identical(.typst_table_parts(topics_only, c("Part", "Subject"))$member[c("first", "last")], list(first = 0L, last = 1L))
  # Without rows or topic columns the table is plain, and its columns are the
  # topic columns not in a heading line, then the others.
  attr(d, "tabtibble_topic_layout") <- c("header", "column")
  plain <- .typst_table_parts(d[0, ], c("Part", "Subject"))$member
  expect_identical(plain[c("n_topic", "first", "last")], list(n_topic = 0L, first = 0L, last = 0L))
  expect_identical(plain$data_cols, c("Subject", "x y"))
})

test_that("a plain table's member binds the table and writes it as it is", {
  d <- data.frame(a = c("x y", "z"), n = c(1.5, -2))
  expect_identical(
    .typst_page_member(.typst_table_parts(d, caption = "T"), "m", "tbl-t"),
    c(
      "#let m = {",
      "  let whole = table(",
      "    columns: 2,",
      "    align: (left, right,),",
      "    table.header(repeat: true, [*a*], [*n*], table.hline(),),",
      "    [x y], [1.5],",
      "    [z], [\\u{2212}2],",
      "    table.hline(),",
      "  )",
      "  (",
      "    whole: form => whole, topics: 0, first: 0, last: 0, topic-words: (), topic-values: (),",
      "    data-words: (([a], [x], [y], [z],), ([n], [1.5], [\\u{2212}2],),),",
      "    names: (\"a\", \"n\",),",
      "    caption: \"T\", label: \"tbl-t\",",
      "    write: decision => whole,",
      "  )",
      "}"
    )
  )
  expect_match(.typst_page_member(.typst_table_parts(d), "m")[[14]], "caption: none, label: none,", fixed = TRUE)
})

test_that("a topic table's member binds its own definitions and writes it in the form decided", {
  d <- data.frame(Part = rep(c("A", "B"), each = 3), x = 1:6)
  attr(d, "tabtibble_topic_layout") <- "auto"
  parts <- .typst_table_parts(d, "Part")
  member <- .typst_page_member(parts, "m")
  # Each definition, as the table has it at the top level, is a `let` in the
  # member's block.
  inner <- member[seq(2, which(member == "  (") - 1)]
  expect_identical(inner, paste0("  ", sub("^#let ", "let ", parts$defs)))
  expect_false(any(grepl("^ *#", inner[grepl("^  let ", inner)])))
  expect_identical(member[[1]], "#let m = {")
  expect_identical(
    member[seq(which(member == "  (") + 1, which(member == "    write: decision => {") - 1)],
    c(
      "    whole: form => tabtibble-topic-table(",
      "      form, tabtibble-topic-plain, tabtibble-topic-plain, tabtibble-topic-plain, tabtibble-topic-plain,",
      "    ),",
      "    topics: 1, first: 0, last: 1,",
      "    topic-words: tabtibble-topic-words, topic-values: tabtibble-topic-values,",
      "    data-words: (([x], [1], [2], [3], [4], [5], [6],),),",
      "    names: (\"Part\", \"x\",),",
      "    caption: none, label: none,"
    )
  )
  # A table that can have no topic column as a column has no words for one.
  attr(d, "tabtibble_topic_layout") <- "header"
  expect_true("    topic-words: (), topic-values: tabtibble-topic-values," %in% .typst_page_member(.typst_table_parts(d, "Part"), "m"))
})

test_that("a member's call writes the decided form, and plain cells for a topic column in the last resort", {
  m <- list(
    n_topic = 2L, first = 0L, last = 2L, auto = TRUE, asked = rep("auto", 2), rows = 7L,
    marked_lines = TRUE, asks = TRUE, caption = "L"
  )
  expect_identical(
    .typst_page_member_call(m),
    c(
      "layout(size => context {",
      "  let form = decision.form",
      "  let strict = not decision.at(\"lenient\", default: false)",
      "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
      "    form,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-claim,",
      "    tabtibble-topic-line-claim,",
      "  )) + 0.01pt <= size.width",
      "  let id = here()",
      "  let starts = tabtibble-topic-starts(id, 7)",
      "  [#metadata((caption: \"L\", asked: (\"auto\",), heading: tabtibble-topic-names.slice(0, form), columns: tabtibble-topic-names.slice(form)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    form,",
      "    if strict { tabtibble-topic-first.with(id, form + 1) } else { tabtibble-topic-plain },",
      "    if strict { tabtibble-topic-more.with(id, starts, form + 1) } else { tabtibble-topic-plain },",
      "    if strict { tabtibble-topic-head.with(claim: claim) } else { tabtibble-topic-plain },",
      "    tabtibble-topic-line.with(id, claim: claim),",
      "  )",
      "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "})"
    )
  )
  # Every topic column in the heading line, given, without asking for room.
  m2 <- utils::modifyList(m, list(first = 2L, last = 2L, auto = FALSE, asked = c("header", "header"), asks = FALSE))
  m2$caption <- NULL
  expect_identical(
    .typst_page_member_call(m2),
    c(
      "layout(size => context {",
      "  let form = decision.form",
      "  let strict = not decision.at(\"lenient\", default: false)",
      "  let id = here()",
      "  [#metadata((caption: none, asked: (\"header\", \"header\",), heading: tabtibble-topic-names.slice(0, form), columns: tabtibble-topic-names.slice(form)))<tabtibble-topic-form>]",
      "  tabtibble-topic-table(",
      "    form,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-plain,",
      "    tabtibble-topic-line.with(id),",
      "  )",
      "  tabtibble-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "})"
    )
  )
})

test_that("a member written with a decision is the table in that form, and in the last resort is never refused", {
  skip_typst_compile_tests()
  d <- data.frame(Part = rep(c("A", "B"), each = 12), Subject = rep(sprintf("S%02d", 1:6), each = 4), x = 1:24, id = sprintf("r%03d", 1:24))
  attr(d, "tabtibble_topic_layout") <- "auto"
  member <- .typst_page_member(.typst_table_parts(d, c("Part", "Subject")), "m")
  page <- c("#set page(width: 10cm, height: 7cm, margin: 0.8cm)", "#set text(size: 9pt)")
  written <- function(decision) {
    compiled <- compile_typst(c(page, member, sprintf("#(m.write)(%s)", decision)))
    expect_silent_typst_compile(compiled)
    compiled$pages
  }
  # Each form is the table the layout of that form gives, word for word.
  for (form in 0:2) {
    forced <- d
    attr(forced, "tabtibble_topic_layout") <- rep(c("header", "column"), c(form, 2 - form))
    alone <- compile_typst(c(page, typst_table_source(forced, c("Part", "Subject"))))
    expect_silent_typst_compile(alone)
    expect_identical(word_places(written(sprintf("(form: %d)", form))), word_places(alone$pages))
  }
  # The last resort writes the topic columns that are columns with plain
  # cells: every row has its value, and nothing is checked.
  narrow <- data.frame(Subject = rep(c("Averyveryverylongsubjectname", "B"), each = 3), id = sprintf("r%d", 1:6))
  attr(narrow, "tabtibble_topic_layout") <- "auto"
  member <- .typst_page_member(.typst_table_parts(narrow, "Subject"), "m")
  refused <- compile_typst(c("#set page(width: 3cm, height: 6cm, margin: 0.5cm)", member, "#(m.write)((form: 0))"))
  expect_true(refused$status != 0L)
  lenient <- compile_typst(c("#set page(width: 3cm, height: 6cm, margin: 0.5cm)", member, "#(m.write)((form: 0, lenient: true))"))
  expect_silent_typst_compile(lenient)
  expect_identical(sum(unlist(lapply(lenient$pages, function(p) p$text)) == "B"), 3L)
})
