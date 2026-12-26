# These tests render a real Quarto document to a Typst PDF and check the
# rendered text; see helper-quarto.R for the shared fixtures and the skip
# condition.

test_that("a tab_tibble renders to Typst with the caption in the List of Tables and a working @tbl- crossref", {
  skip_quarto_tests()

  txt <- render_typst_pdf(c(
    "```{r echo=FALSE}",
    "d_tab <- new_tab_tibble(tibble::tibble(",
    "  table = list(data.frame(x = 1:2, y = c('a', 'b'))),",
    "  caption = 'A fixture table caption',",
    "  label = 'fixture'",
    "))",
    "```",
    "",
    "```{r results='asis'}",
    "knit_print(d_tab)",
    "```",
    "",
    "See @tbl-fixture for details."
  ))

  expect_match(txt, "List of Tables", fixed = TRUE)
  expect_match(txt, "A fixture table caption", fixed = TRUE)
  # the crossref resolved to "Table 1", not a literal "?@tbl-fixture"
  expect_match(txt, "Table 1", fixed = TRUE)
  expect_no_match(txt, "@tbl-fixture", fixed = TRUE)
})

test_that("Typst-significant characters in a caption render literally in the List of Tables", {
  skip_quarto_tests()

  txt <- render_typst_pdf(c(
    "```{r echo=FALSE}",
    "d_tab <- new_tab_tibble(tibble::tibble(",
    "  table = list(data.frame(x = 1)),",
    "  caption = 'Special: 50% * x_y # z',",
    "  label = 'special'",
    "))",
    "```",
    "",
    "```{r results='asis'}",
    "knit_print(d_tab)",
    "```"
  ))

  expect_match(txt, "Special: 50% * x_y # z", fixed = TRUE)
})

test_that("a typst-backend table with a single topic group repeats that group's value once on every continuation page", {
  skip_quarto_tests()

  pages <- render_typst_pdf_pages(c(
    "```{=typst}",
    "#set page(height: 12cm)", # several rows on a page
    "```",
    "",
    "```{r echo=FALSE}",
    "options(tabtibble.backend = 'typst')",
    "d <- data.frame(",
    "  subject = rep('S001', 20),",
    "  time = 0:19,",
    "  value = round((0:19) * 1.1, 1)",
    ")",
    "d_tab <- new_tab_tibble(tibble::tibble(",
    "  table = list(d),",
    "  caption = 'A single-subject listing',",
    "  label = 'onesubject',",
    "  topic_cols = list('subject')",
    "))",
    "```",
    "",
    "```{r results='asis'}",
    "knit_print(d_tab)",
    "```"
  ))

  expect_gte(length(pages), 3)
  n <- length(pages)
  for (p in pages[(n - 2):n]) {
    expect_identical(lengths(regmatches(p, gregexpr("S001", p, fixed = TRUE))), 1L)
    expect_match(p, "value", fixed = TRUE)
  }
})

test_that("a typst-backend table without topic_cols is an ordinary (non-grouped) repeating-header table", {
  skip_quarto_tests()

  txt <- render_typst_pdf(c(
    "```{r echo=FALSE}",
    "options(tabtibble.backend = 'typst')",
    "d_tab <- new_tab_tibble(tibble::tibble(",
    "  table = list(data.frame(x = 1:2, y = c('a', 'b'))),",
    "  caption = 'An ordinary typst-backend table',",
    "  label = 'ordinarytypst'",
    "))",
    "```",
    "",
    "```{r results='asis'}",
    "knit_print(d_tab)",
    "```"
  ))

  expect_match(txt, "An ordinary typst-backend table", fixed = TRUE)
  expect_match(txt, "Table 1", fixed = TRUE)
})

test_that("multiple backends each produce a crossreferenceable, captioned table", {
  skip_quarto_tests()
  skip_if_not_installed("tinytable")

  txt <- render_typst_pdf(c(
    "```{r echo=FALSE}",
    "d_tab <- new_tab_tibble(tibble::tibble(",
    "  table = list(data.frame(x = 1), data.frame(x = 2)),",
    "  caption = c('Markdown backend table', 'Tinytable backend table'),",
    "  label = c('md', 'tt')",
    "))",
    "```",
    "",
    "```{r results='asis'}",
    "options(tabtibble.backend = 'markdown')",
    "knit_print(d_tab$table[1], caption = d_tab$caption[1], label = d_tab$label[1])",
    "options(tabtibble.backend = 'tinytable')",
    "knit_print(d_tab$table[2], caption = d_tab$caption[2], label = d_tab$label[2])",
    "```"
  ))

  expect_match(txt, "Markdown backend table", fixed = TRUE)
  expect_match(txt, "Tinytable backend table", fixed = TRUE)
  expect_match(txt, "Table 1", fixed = TRUE)
  expect_match(txt, "Table 2", fixed = TRUE)
})

test_that("a typst-backend table compiles with its rules, widths, row-header rule, topic labels, and raw cells", {
  skip_quarto_tests()

  txt <- render_typst_pdf(c(
    "```{r echo=FALSE}",
    "options(tabtibble.backend = 'typst')",
    "d <- data.frame(",
    "  Subject = c('S001', 'S002', 'S003'),",
    "  Parameter = c('r.squared', 'lambda.z', 'none'),",
    "  Name = c('$r^2$', '$lambda_z$', NA)",
    ")",
    "attr(d, 'tabtibble_header_cols') <- 1",
    "attr(d, 'tabtibble_widths') <- c(Parameter = 'auto', Name = '1fr')",
    "attr(d, 'tabtibble_topic_layout') <- 'header'",
    "attr(d, 'tabtibble_topic_labels') <- TRUE",
    "attr(d, 'tabtibble_typst_raw') <- 'Name'",
    "d_tab <- new_tab_tibble(tibble::tibble(",
    "  table = list(d),",
    "  caption = 'A table with every attribute',",
    "  label = 'attributes',",
    "  topic_cols = list('Subject')",
    "))",
    "```",
    "",
    "```{r results='asis'}",
    "knit_print(d_tab)",
    "```"
  ))

  expect_match(txt, "A table with every attribute", fixed = TRUE)
  expect_match(txt, "Subject: S001", fixed = TRUE)
  expect_match(txt, "Subject: S003", fixed = TRUE)
  # The math is typeset: its markup is not printed, and the symbols are.
  expect_no_match(txt, "$", fixed = TRUE)
  expect_no_match(txt, "lambda_z", fixed = TRUE)
  # Typst sets math variables in mathematical italic (U+1D45F is r, U+1D706
  # is lambda, U+1D467 is z).
  expect_match(txt, "\U0001D45F2", fixed = TRUE)
  expect_match(txt, "\U0001D706\U0001D467", fixed = TRUE)
})

test_that("printed tab_tibbles with \"tabtibble_page\" are each on the page decided, with their footnotes, references and list of tables", {
  skip_quarto_tests()

  # Two printed tab_tibbles: two tables of eleven numbers, which go on
  # landscape pages together, each with a footnote, and a narrow one, which
  # stays portrait.
  rendered <- render_typst_pdf_pages(
    c(
      "```{r echo=FALSE}",
      "options(tabtibble.backend = 'typst')",
      "wide <- function(k) {",
      "  d <- data.frame(id = sprintf('w%d%02d', k, 1:12))",
      "  for (j in 1:11) d[[sprintf('value%02d', j)]] <- round(1e4 * cos((1:12) * j + k), 1)",
      "  d",
      "}",
      "first <- new_tab_tibble(tibble::tibble(",
      "  table = list(wide(1), wide(2)),",
      "  caption = c('First wide table', 'Second wide table'),",
      "  label = c('widea', 'wideb')",
      "))",
      "attr(first, 'tabtibble_page') <- 'auto'",
      "narrow <- new_tab_tibble(tibble::tibble(",
      "  table = list(data.frame(Arm = rep(c('A', 'B'), each = 3), id = sprintf('n%02d', 1:6))),",
      "  caption = 'A narrow table',",
      "  label = 'narrow',",
      "  topic_cols = list('Arm')",
      "))",
      "attr(narrow, 'tabtibble_page') <- 'auto'",
      "```",
      "",
      "See @tbl-widea, @tbl-wideb and @tbl-narrow.",
      "",
      "```{r echo=FALSE}",
      "knit_print(first, tab_suffix = c('\\n\\nFootnoteone of the first.\\n\\n', '\\n\\nFootnotetwo of the second.\\n\\n'))",
      "```",
      "",
      "Text between the printed tables.",
      "",
      "```{r echo=FALSE}",
      "knit_print(narrow)",
      "```",
      "",
      "```{=typst}",
      typst_pages_page,
      "```"
    ),
    reader = function(pdf) {
      sizes <- pdftools::pdf_pagesize(pdf)
      list(pages = pdftools::pdf_data(pdf), landscape = sizes$width > sizes$height)
    }
  )
  pages <- rendered$pages
  n <- length(pages)
  # What each wrapper decided, as it says it (the last page also has its
  # page number).
  said <- grep("^W", pages[[n]]$text, value = TRUE)
  expect_identical(said, c("W1-1=auto/2/landscape/0/false/false", "W1-2=auto/2/landscape/0/false/false", "W2-1=auto/1/portrait/0/false/false"))
  rendered$pages <- pages[-n]
  rendered$landscape <- rendered$landscape[-n]
  expect_true(all(table_landscape(rendered, c(sprintf("w1%02d", 1:12), sprintf("w2%02d", 1:12), "Footnoteone", "Footnotetwo"))))
  expect_false(any(table_landscape(rendered, c(sprintf("n%02d", 1:6), "between"))))
  # The references and the list of tables number the tables as before.
  words <- unlist(lapply(rendered$pages, function(p) p$text))
  text <- paste(words, collapse = " ")
  expect_match(text, "See Table 1, Table 2 and Table 3.", fixed = TRUE)
  expect_match(text, "Table 1: First wide table", fixed = TRUE)
  expect_match(text, "Table 3: A narrow table", fixed = TRUE)
  expect_match(text, "List of Tables", fixed = TRUE)
  expect_match(text, "Table 2 Second wide table", fixed = TRUE)
})

test_that("the typst backend writes its tables in the language of an HTML document, with caption and crossref", {
  skip_quarto_tests()

  html <- render_quarto_file(quarto_topic_report("html"), "html")
  txt <- paste(readLines(html, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  # Both subjects are cells of the topictable table, each over its two rows.
  expect_identical(lengths(regmatches(txt, gregexpr("rowspan=\"2\"", txt, fixed = TRUE))), 2L)
  expect_match(txt, "Table&nbsp;1: Topics by document", fixed = TRUE)
  expect_match(txt, "href=\"#tbl-bydoc\"", fixed = TRUE)
  # The page setting is for Typst: nothing of it is left in place of a table.
  expect_no_match(txt, "topictable-page", fixed = TRUE)
})

test_that("the typst backend writes its tables in a PDF document of LaTeX, with the LaTeX packages they need", {
  skip_quarto_tests()
  skip_if(Sys.which("lualatex") == "", "LaTeX is not available")

  pdf <- render_quarto_file(quarto_topic_report("pdf"), "pdf")
  txt <- paste(pdftools::pdf_text(pdf), collapse = "\n")
  expect_match(txt, "Table 1: Topics by document", fixed = TRUE)
  expect_match(txt, "S001\\s+1\\s+2\\s+S002\\s+3\\s+4")
})
