# Extracted from test-quarto-render.R:606

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "tabtibble", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
caption_report <- function(spaces, sticky) {
  c(
    "```{r echo=FALSE}",
    "options(tabtibble.backend = 'typst')",
    "tab <- function(i) new_tab_tibble(tibble::tibble(table = list(data.frame(Parameter = sprintf('r%d%03d', i, 1:3), Value = 1:3)), caption = sprintf('Capword%d', i), label = sprintf('cap%d', i)))",
    "printed <- function(i, sticky) if (sticky) knit_print(tab(i)) else cat(sub(tabtibble:::.typst_figure_rules()[[2]], '', knit_print(tab(i)), fixed = TRUE))",
    "```",
    unlist(lapply(seq_along(spaces), caption_report_table, spaces = spaces, sticky = sticky))
  )
}
caption_report_table <- function(i, spaces, sticky) {
  c(
    "```{=typst}", "#pagebreak()", sprintf("#block(height: %dpt)[Spacer%d]", spaces[[i]], i), "```", "",
    "```{r results='asis', echo=FALSE}", sprintf("printed(%d, %s)", i, sticky), "```", ""
  )
}

# test -------------------------------------------------------------------------
skip_quarto_tests()
spaces <- c(565L, 575L, 585L)
for (sticky in c(FALSE, TRUE)) {
    pages <- render_typst_pdf_pages(caption_report(spaces, sticky), reader = pdftools::pdf_data)
    for (i in seq_along(spaces)) {
      spacer <- pages_with(pages, sprintf("Spacer%d", i))
      # The first page lists the tables. Without the rule, the caption is
      # left on the page of the block.
      expect_identical(pages_with(pages, sprintf("Capword%d", i)), c(1L, if (sticky) spacer + 1L else spacer))
      expect_identical(pages_with(pages, sprintf("r%d001", i)), spacer + 1L)
    }
  }
