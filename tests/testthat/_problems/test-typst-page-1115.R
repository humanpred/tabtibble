# Extracted from test-typst-page.R:1115

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "tabtibble", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
page_fixture <- function(kind, n = 30) {
  id <- sprintf("r%03d", seq_len(n))
  numbers <- function(k, scale) {
    as.data.frame(stats::setNames(lapply(seq_len(k), function(j) round(scale * cos(seq_len(n) * j), 1)), sprintf("v%02d", seq_len(k))))
  }
  long_group <- rep(sprintf("Agroupwithanameofmanyletters%sx%d", strrep("q", 30), 1:3), each = 10)[seq_len(n)]
  d <- switch(kind,
    # one line per row, narrow: portrait
    narrow = data.frame(Subject = rep(sprintf("S%02d", 1:6), each = 5)[seq_len(n)], x = seq_len(n), id = id),
    # eleven numbers: too wide for portrait, which a number cannot wrap to
    numbers = cbind(data.frame(id = id), numbers(11, 1e4)),
    # a long group name and ten numbers: as a column too wide even for
    # landscape, in the heading line narrow enough for portrait
    heading = cbind(data.frame(Group = long_group), numbers(10, 1e3), data.frame(id = id)),
    # the same with thirteen numbers: in the heading line only in landscape
    heading_wide = cbind(data.frame(Group = long_group), numbers(13, 1e3), data.frame(id = id)),
    # sixteen wide numbers: too wide for anything
    wide = cbind(data.frame(Group = rep(c("A", "B"), each = n / 2)), numbers(16, 1e5), data.frame(id = id))
  )
  topics <- intersect(c("Subject", "Group"), names(d))
  if (length(topics)) attr(d, "tabtibble_topic_layout") <- "auto"
  list(d = d, topics = topics)
}
page_letter <- "#set page(paper: \"us-letter\", margin: 1in)"
notes_table <- function(n = 40, share = 4, words = 18, seed_words = 7) {
  lorem <- strsplit("lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor", " ")[[1]]
  note <- vapply(seq_len(n), function(i) {
    if (i %% share != 0) return("")
    paste(rep(lorem, 4)[seq_len(4 + (i * seed_words) %% words)], collapse = " ")
  }, "")
  data.frame(
    Subject = rep(sprintf("S%02d", seq_len(n / 5)), each = 5), a = seq_len(n), b = round(seq_len(n) * 3.7, 1),
    note = note, id = sprintf("r%03d", seq_len(n))
  )
}
measure_lines <- function(n_members) {
  c(
    "#pagebreak()",
    "#context for (k, m) in members.enumerate(start: 1) {",
    "  let p = tabtibble-page-prep(m, m.first)",
    "  for (side, area) in ((\"home\", tabtibble-page-area(false)), (\"other\", tabtibble-page-area(true))) {",
    "    let tried = tabtibble-page-try(m, p, m.first, area, height: true)",
    "    let whole = measure(width: area.width, p.whole).height",
    "    let probe = tabtibble-page-probe-fits(m, m.first, area)",
    "    [#(\"M\" + str(k) + \"-\" + side + \"=\" + repr(p.staged) + \"/\" + str(calc.round(tried.height.pt(), digits: 3)) + \"/\"",
    "      + str(calc.round(whole.pt(), digits: 3)) + \"/\" + repr(tried.fits) + \"/\" + repr(probe))]",
    "    linebreak()",
    "  }",
    "}"
  )
}
measured <- function(tables, topic_cols, page = page_letter) {
  doc <- typst_page_document(tables, topic_cols, page = page)
  members <- sprintf("#let members = (%s)", paste0("tabtibble-page-member-", seq_along(tables), ",", collapse = " "))
  open <- grep("^#tabtibble-page\\(", doc)
  compiled <- compile_typst(c(doc[seq_len(open - 1)], members, measure_lines(length(tables))))
  expect_silent_typst_compile(compiled)
  said <- compiled$pages[[length(compiled$pages)]]$text
  pattern <- "^M([0-9]+)-(home|other)=([a-z]+)/([0-9.]+)/([0-9.]+)/([a-z]+)/([a-z]+)$"
  expect_true(all(grepl(pattern, said)))
  data.frame(
    table = as.integer(sub(pattern, "\\1", said)), side = sub(pattern, "\\2", said),
    staged = sub(pattern, "\\3", said) == "true",
    height = as.numeric(sub(pattern, "\\4", said)), whole = as.numeric(sub(pattern, "\\5", said)),
    fits = sub(pattern, "\\6", said) == "true", probe = sub(pattern, "\\7", said) == "true"
  )
}
page_tab_tibble <- function(page = NULL, limit = NULL) {
  x <- data.frame(caption = c("First table", "Second table"), label = c("first", "second"))
  x$table <- list(data.frame(Arm = c("A", "A", "B"), v = 1:3), data.frame(Arm = c("C", "D"), v = 4:5))
  x$topic_cols <- list("Arm", "Arm")
  x <- new_tab_tibble(x)
  attr(x, "tabtibble_page") <- page
  attr(x, "tabtibble_page_limit") <- limit
  x
}
printed <- function(x, ...) {
  with_tabtibble_auto_asis(TRUE, with_tabtibble_render_mode("quarto", with_tabtibble_backend("typst", {
    strsplit(unclass(knit_print(x, ...)), "\n", fixed = TRUE)[[1]]
  })))
}
long_note_table <- function(rows = 2, words = 60, tag = "n") {
  lorem <- strsplit("lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor", " ")[[1]]
  data.frame(
    Parameter = sprintf("P%02d", seq_len(rows)), Arm = "Referencecapsulefastedperiodtwo", Value = round(seq_len(rows) * 1.5, 1),
    Note = paste(rep(lorem, length.out = words), collapse = " "),
    id = sprintf("%s%03d", tag, seq_len(rows))
  )
}
page_heights <- function(tables, page, topic_cols = NULL, between = "#block[A footnote.]", captioned = TRUE) {
  doc <- typst_page_document(tables, topic_cols, page = page, between = between, captioned = captioned)
  open <- which(startsWith(doc, "#tabtibble-page("))
  close <- max(which(doc == "]"))
  members <- sub(", asked.*$", "", sub("#tabtibble-page(", "", doc[open], fixed = TRUE))
  compiled <- compile_typst(c(
    doc[seq_len(open - 1)], "#let body = [", doc[(open + 1):close],
    sprintf("#let members = %s", members),
    "#context {",
    "  let area = tabtibble-page-area(false)",
    "  let tables = members.map(m => tabtibble-page-try(m, tabtibble-page-prep(m, m.first), m.first, area, height: true).height).sum()",
    "  let real = measure(width: area.width, {",
    "    show <tabtibble-page-slot>: it => (members.at(it.value).write)((form: members.at(it.value).first, lenient: true))",
    "    body",
    "  }).height",
    "  let pt(x) = str(calc.round(x.pt(), digits: 3))",
    "  [TOGETHER=#pt(tabtibble-page-together(members, area, body)) TABLES=#pt(tables) REAL=#pt(real)]",
    "}"
  ))
  expect_silent_typst_compile(compiled)
  words <- unlist(lapply(compiled$pages, function(p) p$text))
  value <- function(key) as.numeric(sub(paste0("^", key, "="), "", grep(paste0("^", key, "="), words, value = TRUE)))
  list(together = value("TOGETHER"), tables = value("TABLES"), real = value("REAL"))
}
together_height <- function(tables, page) {
  page_heights(tables, page)$together
}
wide_listing_wrapper <- function(i) {
  s <- wide_listing_shapes[i, ]
  typst_page_wrapper(
    list(wide_listing(s$topics, s$topic_words, s$word_chars, s$n_num, s$upper)),
    list(paste0("Group", seq_len(s$topics))),
    captions = sprintf("Wide listing %d", i), labels = sprintf("tbl-wide-%d", i)
  )
}
captioned_document <- function(x, topic_cols, caption, space, rules = .typst_figure_rules()) {
  c(
    page_letter, "#set text(size: 10pt)", rules, sprintf("#v(%dpt)", space),
    sprintf("#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", caption: figure.caption(position: top, [%s]), [", caption),
    typst_table_source(x, topic_cols),
    "])"
  )
}
breakable_only <- .typst_figure_rules()[[1]]
caption_pair <- function(k) {
  list(data.frame(Parameter = sprintf("f%03d", seq_len(k)), Value = seq_len(k)), data.frame(Parameter = sprintf("s%03d", 1:3), Value = 1:3))
}
second_caption_apart <- function(k, rules) {
  res <- compile_typst_pages(typst_page_document(caption_pair(k), page = page_letter, asked = "landscape", rules = rules, captions = c("Firstcap", "Secondcap")))
  !identical(pages_with(res$pages, "Secondcap"), pages_with(res$pages, "s001"))
}

# test -------------------------------------------------------------------------
skip_typst_compile_tests()
plain <- data.frame(Parameter = sprintf("row%03d", 1:3), Value = 1:3)
topics <- data.frame(Subject = rep(c("S001", "S002"), each = 2), Parameter = sprintf("row%03d", 1:4), Value = 1:4)
cases <- list(list(x = plain, topics = character(0)), list(x = topics, topics = "Subject"))
for (case in cases) {
    # The space leaves room for the caption at the foot of the first page,
    # and none for a row under it. Without the rule, the caption is left
    # there.
    alone <- compile_typst(captioned_document(case$x, case$topics, "Capword", 620, breakable_only))
    expect_silent_typst_compile(alone)
    expect_identical(pages_with(alone$pages, "Capword"), 1L)
    expect_identical(pages_with(alone$pages, "row001"), 2L)
    # With it, the caption is on the page of the first row, once.
    kept <- compile_typst(captioned_document(case$x, case$topics, "Capword", 620))
    expect_silent_typst_compile(kept)
    expect_identical(pages_with(kept$pages, "Capword"), 2L)
    expect_identical(pages_with(kept$pages, "row001"), 2L)
    expect_identical(sum(kept$pages[[2]]$text == "Capword"), 1L)
    # The same in a page wrapper, which decides the portrait page either way.
    page <- c(page_letter, "#v(600pt)")
    alone <- compile_typst_pages(typst_page_document(list(case$x), list(case$topics), page = page, rules = breakable_only, captions = "Capword"))
    expect_identical(c(pages_with(alone$pages, "Capword"), pages_with(alone$pages, "row001")), 1:2)
    kept <- compile_typst_pages(typst_page_document(list(case$x), list(case$topics), page = page, captions = "Capword"))
    expect_identical(c(pages_with(kept$pages, "Capword"), pages_with(kept$pages, "row001")), c(2L, 2L))
    expect_identical(kept$decisions[c("step", "orientation")], alone$decisions[c("step", "orientation")])
    expect_identical(kept$decisions$step, 1L)
  }
