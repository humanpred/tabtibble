# Shared fixtures for rendering a real Quarto document to a Typst PDF
# (test-quarto-render.R, test-rmarkdown-render.R). Slow and requires Quarto
# (with its bundled Typst) and the `tabtibble` package to be actually
# installed (not just `devtools::load_all()`-ed, since Quarto renders in a
# separate R process -- see `find.package()` below). Tests using these skip
# with a message rather than fail when that environment is not available,
# per the package's own contract.

skip_quarto_tests <- function() {
  skip_if_not_installed("quarto")
  skip_if_not_installed("pdftools")
  skip_if_not(isTRUE(quarto::quarto_available()), "Quarto is not available")
  skip_if(length(find.package("tabtibble", quiet = TRUE)) == 0, "tabtibble is not installed (only load_all()-ed)")
}

# The Typst list-of-tables outline call (`figure.where(kind:
# "quarto-float-tbl")`) is Quarto's own internal kind string for a
# crossreferenceable table from computational output, verified against
# Quarto 1.9.37 + Typst 0.14.2. It is not `figure.where(kind: table)` (the
# native Typst table kind); a future Quarto version could rename it, in
# which case only this test fixture needs updating, not tabtibble's R code,
# which never references that string.
quarto_typst_preamble <- c(
  "---",
  "title: Fixture",
  "format:",
  "  typst:",
  "    toc: false",
  "    keep-typ: true",
  "---",
  "",
  "```{=typst}",
  "#outline(title: [List of Tables], target: figure.where(kind: \"quarto-float-tbl\"))",
  "```",
  "",
  "```{r echo=FALSE}",
  "library(tabtibble)",
  "```"
)

# Compile a Typst file with the Typst that Quarto bundles.
#
# Typst writes the PDF all the same when it only warns -- as it does when a
# document's layout does not converge, and the output is then wrong -- and
# `quarto render` does not show its warnings. So every compiled test goes
# through here and reads what the compiler said.
#
# @returns A list of `status` (0 for success) and `output` (everything the
#   compiler printed, one element per line; empty when it had nothing to
#   say).
run_typst_compile <- function(typ, pdf) {
  quote_type <- if (.Platform$OS.type == "windows") "cmd" else "sh"
  output <- suppressWarnings(
    system2(
      quarto::quarto_path(),
      c("typst", "compile", shQuote(typ, type = quote_type), shQuote(pdf, type = quote_type)),
      stdout = TRUE, stderr = TRUE
    )
  )
  status <- attr(output, "status")
  list(status = if (is.null(status)) 0L else status, output = as.character(output))
}

# Fail the test unless the Typst compile succeeded without a word: no
# warning, no error.
expect_silent_typst_compile <- function(compiled) {
  expect_identical(compiled$output, character(0))
  expect_identical(compiled$status, 0L)
}

# `reader` reads the rendered PDF, one element per page:
# `pdftools::pdf_text()` (the default) for each page's text, or
# `pdftools::pdf_data()` for each page's words with their positions (`x`
# and `y`, in points from the page's top left). The fixture keeps the Typst
# source Quarto wrote (`keep-typ`), which is compiled once more for the
# compiler's warnings; any warning fails the test.
render_typst_pdf_pages <- function(body_lines, reader = pdftools::pdf_text) {
  dir <- tempfile("tabtibble-quarto-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  qmd <- file.path(dir, "fixture.qmd")
  pdf <- file.path(dir, "fixture.pdf")
  writeLines(c(quarto_typst_preamble, body_lines), qmd)
  quarto::quarto_render(qmd, output_format = "typst", quiet = TRUE, as_job = FALSE)
  expect_true(file.exists(pdf))
  expect_silent_typst_compile(run_typst_compile(file.path(dir, "fixture.typ"), file.path(dir, "fixture-check.pdf")))
  reader(pdf)
}

render_typst_pdf <- function(body_lines) {
  paste(render_typst_pdf_pages(body_lines), collapse = "\n")
}

# The tests below compile a table's Typst source directly, without Quarto's
# document around it and without an R process of Quarto's: they test the
# code under test (also when it is only `load_all()`-ed) and take a fraction
# of a second each.

skip_typst_compile_tests <- function() {
  skip_if_not_installed("quarto")
  skip_if_not_installed("pdftools")
  skip_if_not(isTRUE(quarto::quarto_available()), "Quarto is not available")
}

# A table's Typst source lines, without the fence of the raw block they are
# written in.
typst_table_source <- function(x, topic_cols = character(0), caption = NULL) {
  src <- utils::capture.output(render_typst_table(x, topic_cols = topic_cols, caption = caption))
  src[!grepl("^```", src)]
}

# A table's Typst source as a document: the page setup, then the table in a
# breakable figure, as Quarto wraps it.
#
# @param x,topic_cols As for `render_typst_table()`.
# @param page Typst source lines written before the table (the page setup).
# @param caption The table's caption, which names it in a compile error (the
#   figure here has none).
# @param size The size of the document's text.
# @returns A character vector of Typst source lines.
typst_table_document <- function(x, topic_cols = character(0), page = "#set page(width: 14cm, height: 8cm, margin: 0.8cm)",
                                 caption = NULL, size = "9pt") {
  c(
    page,
    sprintf("#set text(size: %s)", size),
    "#show figure: set block(breakable: true)",
    "#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", [",
    typst_table_source(x, topic_cols, caption),
    "])"
  )
}

# Compile Typst source lines.
#
# @returns A list of `status` and `output` (see `run_typst_compile()`), and
#   `pages`: `pdftools::pdf_data()` of the PDF, one data.frame of words per
#   page, or `NULL` when the compile failed; and `landscape`, whether each
#   page is wider than it is tall.
compile_typst <- function(lines) {
  dir <- tempfile("tabtibble-typst-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  typ <- file.path(dir, "fixture.typ")
  pdf <- file.path(dir, "fixture.pdf")
  writeLines(enc2utf8(lines), typ, useBytes = TRUE)
  compiled <- run_typst_compile(typ, pdf)
  if (compiled$status == 0L && file.exists(pdf)) {
    compiled$pages <- pdftools::pdf_data(pdf)
    sizes <- pdftools::pdf_pagesize(pdf)
    compiled$landscape <- sizes$width > sizes$height
  }
  compiled
}

# Compile a table and return its pages; a compiler warning or error fails
# the test.
compile_typst_table <- function(x, topic_cols = character(0), ...) {
  compiled <- compile_typst(typst_table_document(x, topic_cols, ...))
  expect_silent_typst_compile(compiled)
  compiled$pages
}

# The numbers of the pages of a document that have `word` on them (see
# `pages_with()`).
#
# @param pages `pdftools::pdf_data()` of the PDF.
word_pages <- function(pages, word) {
  # pages_with() looks for the `id` of a table's rows: here the one word.
  which(pages_with(pages, list(id = word)))
}

# How many times a page of `pdftools::pdf_data()` has `word` on it.
count_word <- function(page, word) {
  sum(page$text == word)
}
