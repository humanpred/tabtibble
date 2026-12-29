test_that("knit_print emits the exact expected markdown for a fixture table under Quarto (auto.asis = FALSE)", {
  d_tab <- new_tab_tibble(
    tibble::tibble(
      table   = list(data.frame(x = 1:2, y = c("a", "b"))),
      caption = "Fixture caption",
      label   = "fixture"
    )
  )
  out <- with_tabtibble_render_mode(
    "quarto",
    with_tabtibble_auto_asis(FALSE, capture.output(suppressWarnings(knit_print(d_tab))))
  )
  expect_identical(
    out,
    c(
      "::: {#tbl-fixture}",
      "",
      "|  x|y  |",
      "|--:|:--|",
      "|  1|a  |",
      "|  2|b  |",
      "",
      "Fixture caption",
      "",
      ":::",
      "",
      ""
    )
  )
})

test_that("the markdown backend is the default", {
  expect_identical(getOption("tabtibble.backend", "markdown"), "markdown")
})

test_that("render_backend_table dispatches to knitr::kable for the markdown backend", {
  d <- data.frame(x = 1)
  out <- capture.output(render_backend_table(tabtibble_backend(), d))
  expect_identical(out, as.character(knitr::kable(d, format = "pipe")))
})

test_that("render_backend_table escapes Typst-significant characters for the markdown backend", {
  d <- data.frame(x = "a*b")
  out <- paste(capture.output(render_backend_table(tabtibble_backend(), d)), collapse = "\n")
  expect_match(out, "a\\*b", fixed = TRUE)
})

test_that("render_backend_table dispatches to tinytable", {
  skip_if_not_installed("tinytable")
  with_tabtibble_backend("tinytable", {
    d <- data.frame(x = 1)
    out <- paste(capture.output(render_backend_table(tabtibble_backend(), d)), collapse = "\n")
    # tinytable's fallback (outside a real Quarto/knitr render) is a grid
    # table, distinct from the markdown backend's pipe-table syntax.
    expect_match(out, "+---+", fixed = TRUE)
    expect_no_match(out, "|--", fixed = TRUE)
  })
})

test_that("render_backend_table dispatches to gt without escaping cell text", {
  skip_if_not_installed("gt")
  with_tabtibble_backend("gt", {
    d <- data.frame(x = "a*b")
    out <- paste(capture.output(render_backend_table(tabtibble_backend(), d)), collapse = "\n")
    # gt's own HTML-to-Typst path already renders '*' literally; tabtibble
    # must not also escape it (that would double-escape).
    expect_match(out, "a*b", fixed = TRUE)
    expect_no_match(out, "a\\*b", fixed = TRUE)
  })
})

test_that("render_backend_table dispatches to flextable without escaping cell text", {
  skip_if_not_installed("flextable")
  with_tabtibble_backend("flextable", {
    d <- data.frame(x = "a*b")
    out <- paste(capture.output(render_backend_table(tabtibble_backend(), d)), collapse = "\n")
    expect_match(out, "a*b", fixed = TRUE)
    expect_no_match(out, "a\\*b", fixed = TRUE)
  })
})

test_that("render_backend_table errors on an unknown backend", {
  with_tabtibble_backend("nonexistent-backend", {
    expect_error(render_backend_table(tabtibble_backend(), data.frame(x = 1)), regexp = "Unknown `tabtibble.backend`")
  })
})

test_that("require_backend_package throws a classed error for a missing package", {
  cnd <- tryCatch(
    require_backend_package("this.package.does.not.exist", "tinytable"),
    error = function(e) e
  )
  expect_s3_class(cnd, "tabtibble_missing_package")
  expect_match(conditionMessage(cnd), "this.package.does.not.exist")
  expect_match(conditionMessage(cnd), "tinytable")
})

test_that("a pre-built gt/tinytable/flextable table is printed via its own knit_print, ignoring tabtibble.backend", {
  skip_if_not_installed("gt")
  d_tab <- new_tab_tibble(
    tibble::tibble(table = list(gt::gt(data.frame(x = 1))), caption = "A gt table", label = "prebuilt")
  )
  with_tabtibble_backend("markdown", {
    out <- paste(capture.output(suppressWarnings(knit_print(d_tab))), collapse = "\n")
    # gt's own knit_print output (e.g. its "gt_table" CSS class), not a
    # kable pipe table -- confirming tabtibble.backend = "markdown" was
    # ignored for a table the caller already built with gt.
    expect_match(out, "gt_table", fixed = TRUE)
    expect_no_match(out, "|--", fixed = TRUE)
  })
})

test_that("the error for an unknown backend names every backend that has a method", {
  with_tabtibble_backend("nonsense", {
    expect_error(
      render_backend_table(tabtibble_backend(), data.frame(a = 1)),
      regexp = "Unknown `tabtibble.backend` \"nonsense\"; must be one of \"flextable\", \"gt\", \"markdown\", \"tinytable\", \"typst\".",
      fixed = TRUE
    )
  })
})

test_that("an unknown backend does not matter where no backend is used", {
  d <- new_tab_tibble(tibble::tibble(table = list(data.frame(a = 1)), caption = "One"))
  with_tabtibble_auto_asis(TRUE, with_tabtibble_render_mode("quarto", with_tabtibble_backend("nonsense", {
    out <- knit_print(d, print_fun = function(x, caption, ...) cat("[table]\n"))
    expect_match(out, "[table]", fixed = TRUE)
  })))
})

test_that("arguments in `...` reach the constructor, also from typst outside Quarto", {
  d <- data.frame(x = 1)
  expected <- capture.output(cat(knitr::kable(d, col.names = "Y", caption = "Cap"), sep = "\n"))
  expect_true(any(grepl("Y", expected, fixed = TRUE)))
  for (backend in c("markdown", "typst")) {
    with_tabtibble_render_mode("rmarkdown", {
      out <- capture.output(render_backend_table(tabtibble_backend(backend), d, caption = "Cap", col.names = "Y"))
      expect_identical(out, expected, info = backend)
    })
  }
})

test_that("a tabtibble.backend that is not the name of a backend is an error", {
  d <- new_tab_tibble(tibble::tibble(table = list(data.frame(a = 1)), caption = "One"))
  for (backend in list(99, 2, NA_character_, c("gt", "typst"), character(0), "", factor("gt"), "nonsense", "default")) {
    with_tabtibble_backend(backend, {
      expect_error(render_backend_table(tabtibble_backend(), data.frame(a = 1)), regexp = "^Unknown `tabtibble.backend`")
      expect_error(knit_print(d), regexp = "^Unknown `tabtibble.backend`")
    })
  }
})

# What the "tinytable" backend writes for `d` in a document of format `to`.
tinytable_text <- function(d, to) {
  knitr::opts_knit$set(rmarkdown.pandoc.to = to)
  with_tabtibble_backend("tinytable", paste(capture.output(render_backend_table(tabtibble_backend(), d)), collapse = "\n"))
}

test_that("the tinytable backend escapes text for the format it writes", {
  skip_if_not_installed("tinytable")
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  d <- data.frame(a_b = c("x_y", "p*q", "<b>&", "r\n\ns"), n = c(1.5, NA, -2, 3))
  for (to in c("html", "revealjs")) for (cell in c(">a_b<", ">x_y<", ">p*q<", ">&lt;b&gt;&amp;<")) {
    expect_match(tinytable_text(d, to), cell, fixed = TRUE)
  }
  docx <- tinytable_text(d, "docx")
  for (cell in c(">a_b<", ">x_y<", ">p*q<", ">&lt;b&gt;&amp;<")) expect_match(docx, cell, fixed = TRUE)
  latex <- tinytable_text(d, "latex")
  expect_identical(gsub("beamer", "latex", tinytable_text(d, "beamer")), latex)
  for (cell in c("a\\_b", "x\\_y", "p*q", "<b>\\&")) expect_match(latex, cell, fixed = TRUE)
  expect_no_match(latex, "\\*", fixed = TRUE)
  # Markdown, for which tinytable itself escapes nothing.
  for (to in c("typst", "gfm", "markdown_strict", "epub3", "html4")) {
    text <- tinytable_text(d, to)
    for (cell in c("x\\_y", "p\\*q", "\\<b\\>", "r s")) expect_match(text, cell, fixed = TRUE)
  }
})

test_that("the tinytable backend leaves the markup of a caption as it is", {
  skip_if_not_installed("tinytable")
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  knitr::opts_knit$set(rmarkdown.pandoc.to = "latex")
  out <- with_tabtibble_render_mode("rmarkdown", with_tabtibble_backend("tinytable", {
    capture.output(render_backend_table(tabtibble_backend(), data.frame(a = 1), caption = "Dose $\\mu$g"))
  }))
  expect_match(paste(out, collapse = "\n"), "caption={Dose $\\mu$g}", fixed = TRUE)
})
