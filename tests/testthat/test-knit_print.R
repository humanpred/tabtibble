test_that("knit_print.tab_tibble (and implicitly knit_print.tab_list and print_tabtibble.tab_pander)", {
  d_tab_prep <- tidyr::nest(mtcars, table = !"cyl")
  d_tab_prep <- dplyr::mutate(d_tab_prep, caption = glue::glue("Cars with {cyl} cylinders"))
  d_tab <- new_tab_tibble(d_tab_prep)
  with_tabtibble_auto_asis(FALSE, {
    expect_output(
      suppressWarnings(knit_print(d_tab)),
      regexp = "Cars with 8 cylinders"
    )
    expect_output(
      suppressWarnings(knit_print(d_tab, tab_prefix = "foo")),
      regexp = "foo"
    )

    # print_fun uses a custom function
    expect_output(
      suppressWarnings(knit_print(d_tab, print_fun = function(x, ...) print(head(x, 1)))),
      regexp = "mpg  disp    hp  drat    wt  qsec    vs    am  gear  carb"
    )
  })
})

test_that("tab_suffix = NULL writes nothing after the tables, as an empty suffix does", {
  d_tab <- data.frame(caption = c("First", "Second"))
  d_tab$table <- list(data.frame(v = 1:2), data.frame(v = 3:4))
  d_tab <- new_tab_tibble(d_tab)
  with_tabtibble_auto_asis(TRUE, {
    none <- unclass(knit_print(d_tab, tab_suffix = NULL))
    empty <- unclass(knit_print(d_tab, tab_suffix = ""))
    spaced <- unclass(knit_print(d_tab))
    marked <- unclass(knit_print(d_tab, tab_suffix = "\n\nSUFFIX\n\n"))
    unmarked <- unclass(knit_print(d_tab, tab_suffix = "\n\n\n\n"))
  })
  expect_identical(none, empty)
  # The suffix is written after each table: one with a mark differs from one
  # of the same shape without it only by the mark.
  expect_false(identical(none, spaced))
  expect_identical(lengths(regmatches(marked, gregexpr("SUFFIX", marked, fixed = TRUE))), 2L)
  expect_identical(gsub("SUFFIX", "", marked, fixed = TRUE), unmarked)
})

test_that("the text of tab_prefix and tab_suffix has a blank line on both sides", {
  expect_identical(capture.output(cat_apart("Note.")), c("", "", "Note.", ""))
  for (text in c("Note.", "\nNote.\n", "\n\nNote.\n\n", "\n\nNote.", "Note.\n\n")) {
    expect_identical(capture.output(cat_apart(text)), capture.output(cat("\n\nNote.\n\n")))
  }
  expect_identical(capture.output(cat_apart("")), character(0))
  expect_identical(capture.output(cat_apart("\n")), "")

  d <- new_tab_tibble(tibble::tibble(table = list(data.frame(a = 1), data.frame(a = 2)), caption = c("One", "Two")))
  for (mode in c("quarto", "rmarkdown")) {
    out <- with_tabtibble_render_mode(mode, with_tabtibble_auto_asis(TRUE, {
      strsplit(unclass(knit_print(d, tab_prefix = "Before.", tab_suffix = "After.")), "\n", fixed = TRUE)[[1]]
    }))
    for (text in c("Before.", "After.")) {
      at <- which(out == text)
      expect_length(at, 2)
      expect_identical(out[at - 1], c("", ""))
      expect_true(all(is.na(out[at + 1]) | out[at + 1] == ""))
    }
  }
})
