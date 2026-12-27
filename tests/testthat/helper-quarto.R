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

# Render a Quarto document in `format` and return the path of the output.
render_quarto_file <- function(lines, format) {
  dir <- tempfile("tabtibble-quarto-")
  dir.create(dir)
  qmd <- file.path(dir, "fixture.qmd")
  out <- file.path(dir, paste0("fixture.", format))
  writeLines(lines, qmd)
  quarto::quarto_render(qmd, output_format = format, quiet = TRUE, as_job = FALSE)
  expect_true(file.exists(out))
  out
}

# A document with one table of the "typst" backend that has a topic column
# and a page setting, and a reference to it.
quarto_topic_report <- function(format) {
  c(
    "---",
    "title: Fixture",
    sprintf("format: %s", format),
    "---",
    "",
    "```{r echo=FALSE}",
    "library(tabtibble)",
    "options(tabtibble.backend = 'typst')",
    "d_tab <- new_tab_tibble(tibble::tibble(",
    "  table = list(data.frame(Subject = rep(c('S001', 'S002'), each = 2), value = 1:4)),",
    "  caption = 'Topics by document',",
    "  label = 'bydoc',",
    "  topic_cols = list('Subject')",
    "))",
    "attr(d_tab, 'tabtibble_page') <- 'auto'",
    "knit_print(d_tab)",
    "```",
    "",
    "See @tbl-bydoc."
  )
}

# The page that lists what each wrapper of a document decided (see
# `topictable::topic_table_page_open()`), one word per fact.
typst_pages_page <- c(
  "#set page(width: auto, height: auto, margin: 1cm, columns: 1, flipped: false)",
  "#context for (index, record) in query(<topictable-page>).enumerate(start: 1) {",
  "  for (k, t) in record.value.tables.enumerate(start: 1) {",
  "    [#(\"W\" + str(index) + \"-\" + str(k) + \"=\" + record.value.asked + \"/\" + str(record.value.step) + \"/\"",
  "      + record.value.orientation + \"/\" + str(t.form) + \"/\" + repr(t.overruns) + \"/\" + repr(record.value.one-page))]",
  "    linebreak()",
  "  }",
  "}"
)

# Whether each page that has any of `ids` among its words is landscape.
#
# @param compiled A list of `pages` (`pdftools::pdf_data()`) and `landscape`
#   (whether each page is wider than it is tall).
table_landscape <- function(compiled, ids) {
  on <- vapply(compiled$pages, function(page) any(page$text %in% ids), logical(1))
  compiled$landscape[on]
}
