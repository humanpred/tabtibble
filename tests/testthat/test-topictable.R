# What the table of the "typst" backend looks like is tested in topictable;
# these tests are of what tabtibble gives it.

backend_lines <- function(...) {
  with_tabtibble_render_mode("quarto", with_tabtibble_backend("typst", capture.output(render_backend_table(tabtibble_backend(), ...))))
}
topictable_lines <- function(...) {
  c("```{=typst}", format(topictable::topic_table(...)), "```")
}

test_that("each attribute of a table is given to its argument of topic_table()", {
  d <- data.frame(Part = c("A", "A", "B"), Subject = c("S1", "S2", "S3"), Name = c("$x$", "b", "c"), v = 1:3)
  topics <- c("Part", "Subject")
  plain <- topictable_lines(d, topic_cols = topics)
  expect_identical(backend_lines(d, topic_cols = topics), plain)
  cases <- list(
    align = list("tabtibble_align", c(Name = "center", v = "left")),
    widths = list("tabtibble_widths", c(Name = "2fr", v = "3cm")),
    header_cols = list("tabtibble_header_cols", 1),
    raw_cols = list("tabtibble_typst_raw", "Name"),
    topic_layout = list("tabtibble_topic_layout", c(Part = "header", Subject = "column")),
    topic_continued = list("tabtibble_topic_continued", "(cont.)"),
    topic_continued = list("tabtibble_topic_continued", NA)
  )
  for (i in seq_along(cases)) {
    with_attr <- d
    attr(with_attr, cases[[i]][[1]]) <- cases[[i]][[2]]
    expected <- do.call(topictable_lines, c(list(d, topic_cols = topics), stats::setNames(cases[[i]][2], names(cases)[[i]])))
    expect_false(identical(expected, plain), info = cases[[i]][[1]])
    expect_identical(backend_lines(with_attr, topic_cols = topics), expected, info = cases[[i]][[1]])
  }
  # Labels show in a heading line only.
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_labels") <- TRUE
  expect_identical(
    backend_lines(d, topic_cols = topics),
    topictable_lines(d, topic_cols = topics, topic_layout = "header", topic_labels = TRUE)
  )
})

test_that("an alignment for a topic column is not used, and one for an unknown column is an error", {
  d <- data.frame(Subject = c("S1", "S2"), v = 1:2)
  attr(d, "tabtibble_align") <- c(Subject = "right", v = "center")
  expect_identical(
    backend_lines(d, topic_cols = "Subject"),
    topictable_lines(d, topic_cols = "Subject", align = c(v = "center"))
  )
  attr(d, "tabtibble_align") <- c(w = "center")
  expect_error(backend_lines(d, topic_cols = "Subject"), regexp = "^`align`", class = "topictable_error_align")
  # The error says which table it is about.
  expect_error(
    backend_lines(d, topic_cols = "Subject", caption = "Listing"),
    regexp = '^Table "Listing": `align`', class = "topictable_error_align"
  )
})

test_that("a grouped tibble has the topic columns it is given, not its groups", {
  d <- dplyr::group_by(data.frame(Subject = c("S1", "S2"), v = 1:2), Subject)
  plain <- topictable_lines(data.frame(Subject = c("S1", "S2"), v = 1:2))
  expect_identical(backend_lines(d, topic_cols = NULL), plain)
  expect_identical(backend_lines(d), plain)
})

test_that("the caption names the table, and one without text names nothing", {
  d <- data.frame(Subject = c("S1", "S1"), v = 1:2)
  expect_identical(
    backend_lines(d, topic_cols = "Subject", caption = "Listing of things"),
    topictable_lines(d, topic_cols = "Subject", caption = "Listing of things")
  )
  plain <- topictable_lines(d, topic_cols = "Subject")
  for (caption in list(NULL, NA_character_, "", " \t")) {
    expect_identical(backend_lines(d, topic_cols = "Subject", caption = caption), plain)
  }
})

test_that("the session's topictable options apply", {
  d <- data.frame(Subject = c("S1", "S2"), v = 1:2)
  old <- options(topictable.options = topictable::topictable_options(topic_layout = "header"))
  on.exit(options(old))
  expect_identical(backend_lines(d, topic_cols = "Subject"), topictable_lines(d, topic_cols = "Subject", topic_layout = "header"))
})

test_that("what a table needs from its document is given to knitr", {
  old <- knitr::knit_meta(clean = TRUE)
  on.exit({
    knitr::knit_meta(clean = TRUE)
    knitr::knit_meta_add(old)
    rm("knit_print.tabtibble_test_table", envir = globalenv())
  })
  assign(
    "knit_print.tabtibble_test_table",
    function(x, ...) knitr::asis_output("the table", meta = list("a LaTeX package")),
    envir = globalenv()
  )
  expect_identical(
    capture.output(emit_knit_print(structure(list(), class = "tabtibble_test_table"))),
    "the table"
  )
  expect_identical(unlist(knitr::knit_meta(clean = FALSE)), "a LaTeX package")
  # knitr's cache keeps only what comes with the value of knit_print(): what
  # this call added, and not what was there before.
  tables <- structure(list(structure(list(), class = "tabtibble_test_table")), class = "tab_list")
  printed <- with_tabtibble_auto_asis(TRUE, knit_print(tables, caption = "x"))
  expect_identical(attr(printed, "knit_meta"), list("a LaTeX package"))
  plain <- with_tabtibble_auto_asis(TRUE, knit_print(new_tab_list(list(data.frame(a = 1))), caption = "x"))
  expect_identical(attr(plain, "knit_meta"), list())
})

test_that("render_backend_table falls back to markdown for the typst backend outside Quarto", {
  d <- data.frame(x = 1)
  with_tabtibble_render_mode("rmarkdown", with_tabtibble_backend("typst", {
    out <- paste(capture.output(render_backend_table(tabtibble_backend(), d)), collapse = "\n")
    expect_no_match(out, "{=typst}", fixed = TRUE)
    expect_match(out, "|", fixed = TRUE)
  }))
})

test_that("markdown/tinytable/gt/flextable backends ignore topic_cols gracefully (values repeat)", {
  d <- data.frame(subject = c("S1", "S1"), value = 1:2)
  with_tabtibble_backend("markdown", {
    out <- paste(capture.output(render_backend_table(tabtibble_backend(), d, topic_cols = "subject")), collapse = "\n")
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
    out <- paste(capture.output(render_backend_table(tabtibble_backend(), d)), collapse = "\n")
    expect_match(out, "\\$r\\^2\\$", fixed = TRUE)
    expect_no_match(out, "vline", fixed = TRUE)
  }))
  # The typst backend falls back to markdown outside Quarto, escaping the raw
  # column there too.
  with_tabtibble_render_mode("rmarkdown", with_tabtibble_backend("typst", {
    out <- paste(capture.output(render_backend_table(tabtibble_backend(), d)), collapse = "\n")
    expect_match(out, "\\$r\\^2\\$", fixed = TRUE)
  }))
  for (backend in c("tinytable", "gt", "flextable")) {
    skip_if_not_installed(backend)
    with_tabtibble_render_mode("quarto", with_tabtibble_backend(backend, {
      expect_no_error(utils::capture.output(render_backend_table(tabtibble_backend(), d)))
    }))
  }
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
      expect_identical(out[2:3], unname(topictable::typst_figure_rules()))
    })
    with_tabtibble_backend("markdown", {
      out <- capture.output(suppressWarnings(knit_print(d_tab)))
      expect_false(any(grepl("breakable: true", out, fixed = TRUE)))
    })
  }))
})
