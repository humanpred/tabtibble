test_that("the page settings of a printed tab_tibble are checked, with errors that say what is allowed", {
  expect_identical(resolve_typst_page(NULL), "none")
  for (page in c("none", "auto", "portrait", "landscape")) expect_identical(resolve_typst_page(page), page)
  for (bad in list("Auto", c("auto", "none"), NA_character_, 1, TRUE)) {
    expect_error(resolve_typst_page(bad), "must be one of \"none\", \"auto\", \"portrait\" or \"landscape\"", fixed = TRUE)
  }
})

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

test_that("\"none\", the default, prints a tab_tibble as it was printed before", {
  none <- printed(page_tab_tibble())
  expect_identical(printed(page_tab_tibble("none")), none)
  expect_false(any(grepl("topictable-page", none)))
  # One table after another, each in its div.
  expect_identical(sum(none == "```{=typst}"), 4L)
})

test_that("a wrapper encloses the tables and their suffixes, each table a slot in its div", {
  out <- printed(page_tab_tibble("auto", 1.25), tab_suffix = c("\n\nNote one.\n\n", "\n\nNote two.\n\n"))
  open <- which(startsWith(out, "#topictable-page("))
  expect_identical(out[open], "#topictable-page((topictable-page-member-1, topictable-page-member-2,), asked: \"auto\", limit: 1.25)[")
  close <- which(out == "]")
  expect_length(close, 1L)
  slots <- grep("<topictable-page-slot>$", out)
  expect_identical(out[slots], c("#metadata(0)<topictable-page-slot>", "#metadata(1)<topictable-page-slot>"))
  divs <- which(startsWith(out, "::: {#tbl-"))
  expect_identical(out[divs], c("::: {#tbl-first}", "::: {#tbl-second}"))
  notes <- which(out %in% c("Note one.", "Note two."))
  expect_true(all(open < divs & divs < slots & slots < notes & notes < close))
  # The members are defined before the wrapper, with their labels.
  expect_true(all(c("#let topictable-page-member-1 = {", "#let topictable-page-member-2 = {") %in% out[seq_len(open)]))
  expect_true(any(grepl("caption: \"First table\", label: \"tbl-first\",", out[seq_len(open)], fixed = TRUE)))
  # The tab_tibble's own attributes, or the arguments, give the setting.
  opening <- function(out) out[startsWith(out, "#topictable-page(")]
  expect_identical(opening(printed(page_tab_tibble("landscape"))),
    "#topictable-page((topictable-page-member-1, topictable-page-member-2,), asked: \"landscape\", limit: auto)[")
  expect_identical(opening(printed(page_tab_tibble(), typst_page = "portrait")),
    "#topictable-page((topictable-page-member-1, topictable-page-member-2,), asked: \"portrait\", limit: auto)[")
})

test_that("tab_suffix is one string for all tables or one for each", {
  out <- printed(page_tab_tibble(), tab_suffix = c("\nS1\n", "\nS2\n"))
  expect_true(all(c("S1", "S2") %in% out))
  expect_error(printed(page_tab_tibble(), tab_suffix = c("a", "b", "c")), "one string for each table", fixed = TRUE)
  expect_error(printed(page_tab_tibble(), tab_suffix = 1), "one string for each table", fixed = TRUE)
  expect_error(printed(page_tab_tibble("Landscape")), "must be one of", fixed = TRUE)
  expect_error(printed(page_tab_tibble("auto", 0)), class = "topictable_error")
  expect_error(printed(page_tab_tibble("auto"), typst_top_level = NA), "single TRUE or FALSE", fixed = TRUE)
})

test_that("a caller that does not print at the top level gets the tables without a wrapper, and a message", {
  none <- printed(page_tab_tibble())
  expect_message(
    out <- printed(page_tab_tibble("auto"), typst_top_level = FALSE),
    class = "tabtibble_message_typst_page_not_top_level"
  )
  expect_identical(out, none)
  # A print_fun: tabtibble does not write the tables, so it cannot wrap them.
  expect_message(
    printed(page_tab_tibble("auto"), print_fun = function(x, caption, ...) cat("[table]\n")),
    class = "tabtibble_message_typst_page_unavailable"
  )
  # Outside Quarto, or with another backend, there is no Typst to wrap.
  expect_silent(with_tabtibble_auto_asis(TRUE, with_tabtibble_render_mode("quarto", with_tabtibble_backend("markdown", {
    knit_print(page_tab_tibble("auto"))
  }))))
})

test_that("only a document of Typst gets a page wrapper", {
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  wrapped <- function(to) {
    knitr::opts_knit$set(rmarkdown.pandoc.to = to)
    typst_page_wrapped(list(data.frame(a = 1)), "auto", "quarto", tabtibble_backend("typst"), NULL, TRUE)
  }
  targets <- c("typst", "html", "latex", "docx", "gfm", "commonmark", "odt", "pptx")
  expect_identical(vapply(targets, wrapped, logical(1), USE.NAMES = FALSE), targets == "typst")
})
