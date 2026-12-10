#' @importFrom knitr knit_print
#' @export
knitr::knit_print

#' Print a tab_tibble
#'
#' @param x The `tab_tibble` object to print
#' @param ... Passed to subsequent methods
#' @param typst_page,typst_page_limit How the tables choose their page
#'   orientation, and the wrap limit of that choice: by default the
#'   `"tabtibble_page"` and `"tabtibble_page_limit"` attributes of `x`. See
#'   `knit_print.tab_list()`.
#' @returns The result of `knit_print(x$table, ...)`: by default (see
#'   `knit_print.tab_list()`) a `knitr::asis_output()` value, so a chunk
#'   printing a `tab_tibble` needs no `results='asis'`.
#' @family knitters
#' @export
knit_print.tab_tibble <- function(x, ..., typst_page = attr(x, "tabtibble_page", exact = TRUE),
                                  typst_page_limit = attr(x, "tabtibble_page_limit", exact = TRUE)) {
  knit_print(
    x$table,
    caption = x$caption, label = x$label, topic_cols = x[["topic_cols"]],
    typst_page = typst_page, typst_page_limit = typst_page_limit, ...
  )
}

#' Print a tab_list
#'
#' @details
#' Individual tables are printed with the `print_tabtibble()` S3 generic
#' function. Under Quarto (see `detect_render_mode()`), each table is
#' wrapped in a fenced Div with id `#tbl-<label>` (Quarto's syntax for a
#' crossreferenceable table from computational output), so `@tbl-<label>`
#' resolves and, when the report target is Typst, the table appears in a
#' Typst `#outline(target: figure.where(kind: "quarto-float-tbl"))` (the
#' list of tables; that outline call belongs in the report template, not
#' here). The caption is emitted once, as the Div's trailing paragraph,
#' which Quarto promotes to the figure's caption; it is Typst/Pandoc-escaped
#' (see `escape_typst()`) so caption text containing markup-significant
#' characters renders literally.
#'
#' Under plain R Markdown, that Div is skipped: rendered by plain Pandoc
#' (no Quarto filter to interpret it), it would show up as a literal,
#' uncaptioned wrapper rather than a table figure. Instead, each table
#' carries an ordinary caption the output target understands -- see
#' `render_backend_table()` -- so a report that never used Quarto keeps
#' working exactly as it did before crossref support was added.
#'
#' By default (the `tabtibble.knitr.auto.asis` option, `TRUE`), the
#' rendered markdown is captured and returned as `knitr::asis_output()`,
#' the same mechanism pander uses for its `knitr.auto.asis` option: knitr
#' inserts an asis-classed return value into the document directly,
#' whatever the chunk's own `results` setting, so a chunk printing a
#' `tab_tibble`/`tab_list` needs no `results='asis'` chunk option. Set
#' `options(tabtibble.knitr.auto.asis = FALSE)` to opt out and go back to
#' writing directly with `cat()` (requiring `results='asis'`, with a
#' warning when it is missing) -- useful if something downstream needs to
#' see the literal `cat()` side effect rather than a returned value.
#'
#' @section Page orientation (Typst):
#'
#' **The caller's guarantee.** With `typst_page` other than `"none"`, the
#' tables must be printed at the top level of the document: not inside a
#' Quarto div (a callout, a layout of columns), a list, or a Typst block,
#' box, grid or page header. Typst refuses to change the page inside any of
#' these, with the compile error "page configuration is not allowed inside
#' of containers", which stops the document, and Typst cannot tell from
#' inside the wrapper where it is. Where a table goes on the document's own
#' page the wrapper writes no page and nothing fails, so the error comes
#' only with a table that changes the page. A caller that cannot promise the
#' top level gives `typst_top_level = FALSE`: the tables are then printed as
#' with `"none"`, with a message of class
#' `tabtibble_message_typst_page_not_top_level`.
#'
#' Under Quarto with the `"typst"` backend (see `render_typst_table()`), a
#' printed `tab_list` (and a `tab_tibble`, through its `"tabtibble_page"`
#' attribute) can choose the orientation of the pages its tables are on, and
#' it chooses it once for all of them, so that tables with the same columns
#' look alike. The tables, with their captions and with the text of
#' `tab_suffix` (a table's footnotes), are written inside one wrapper, which
#' decides when the document is compiled, from the page's settings and from
#' measuring the tables, never from where anything was laid out:
#'
#' * `"none"` (the default): no wrapper; the tables are printed as before.
#' * `"auto"`: the first of these steps that every table passes. The *home*
#'   page is the page as the document sets it where the tables are printed;
#'   the *flipped* page is the home page turned (`page(flipped: true)`),
#'   used only where its text is wider than the home page's (so a document
#'   whose page is already landscape never turns a table's page).
#'   1. The home page, every topic column a column (or the layout given):
#'      the table *fits* (no column narrower than the longest word of its
#'      values or of its header, no heading line narrower than the longest
#'      word in it, and no topic value too tall for the page), and it is no
#'      more than `typst_page_limit` times as tall as it would be on the
#'      flipped page. A table that is not narrowed (nothing in it wraps)
#'      passes the last test without being measured. And where every table
#'      fits but one is over that limit, the tables still stay when together
#'      they are no taller than the home page's text: a table that fits
#'      one page is not turned for wrapping, as a turned page starts and ends
#'      its tables on pages of their own. "Together" is the tables' heights
#'      on the home page and what is written around them inside the wrapper
#'      (captions, `tab_suffix` text, the space between them), against the
#'      page's whole text height, wherever on a page the tables fall. The
#'      record says so (`one-page: true`).
#'   2. The flipped page, every topic column a column, where the table fits.
#'   3. The home page, with the fewest outer topic columns in the heading
#'      line with which every table fits (with a `tabtibble_topic_layout` of
#'      `"auto"`). All the tables take that same form.
#'   4. The same on the flipped page.
#'   5. The last resort: the flipped page where there is one, with every
#'      topic column that can be in the heading line in it, and nothing
#'      refused: a column or a heading line too narrow for its words lets
#'      them run over, and a topic column that has to stay a column (a table
#'      whose every column is a topic column) shows its value in every row.
#' * `"portrait"` or `"landscape"`: the tables are on a page of that
#'   orientation (the home page or the flipped page, whichever it is, where
#'   the page can be turned), in the first form, from every topic column a
#'   column on, in which every table fits there; otherwise in the last
#'   resort's form on that page. Only the orientation is given; the form is
#'   still found by measuring. The step recorded is 1 or 3 on the home page,
#'   2 or 4 on the flipped one, and 5 for the last resort.
#'
#' A page of automatic size in a direction (`width: auto` or `height: auto`)
#' grows with its content that way, so it is never turned, a table on a page
#' of automatic width is never too narrow, and one on a page of automatic
#' height is never too tall: the steps that can still be decided are taken
#' on the home page (1, then 3, then the last resort, without the wrap
#' limit), and the record's orientation is `"auto"`. So is it with
#' `"portrait"` or `"landscape"` there: such a page is never turned, the
#' tables take the first form that fits on it, and the record says `"auto"`.
#'
#' `typst_page_limit` is the wrap limit of step 1. Its default is the ratio
#' of the heights of the text on the home page and on the flipped page
#' (about 1.4 on US letter with margins of an inch: (11 - 2) / (8.5 - 2)), so
#' that by default a table stays on the home page unless the flipped page
#' would need fewer pages for it. A larger limit favors the home page, a
#' smaller one the flipped page. A table's height changes in steps with the
#' page's width (a cell wraps to one more line or not), while the default
#' limit changes smoothly with it, so near the boundary a small change of
#' the page's width can change the choice, each time following the rule.
#'
#' The heights and the column widths the decision is made from are worked
#' out as Typst lays the table out: each column's width without bounds is
#' measured once (its column header in the header's row of a table, so that
#' a rule of the document for that row applies), the widths Typst then gives
#' the columns in the page's width are worked out from them as Typst works
#' them out, and the table's height is measured at those widths (only the
#' one wrapping column, where one column wraps and the others are one line).
#' Under Typst 0.14.2 and 0.15.1 these are the whole table measured, to
#' 0.001pt, also under rules of the document for the column header's row
#' (bold, smaller, larger text). Under such a rule the words of a topic
#' column's values are measured as the body shows them, by the decision and
#' by the table's own check of a column too narrow alike (one definition),
#' so a form the decision takes is never refused because of the rule. The
#' limit is that of the room for marks
#' (see `render_typst_table()`): the other cells are measured as the first
#' row under the column header, so a rule of the document for a row further
#' down by its number is not taken into account, and the heights can then
#' differ from the table's. A topic column's words are measured as that
#' first row shows them, so a rule that makes its text wider can make the
#' decision move on, or a table be refused, although its values fit (see
#' the stated limits of `render_typst_table()`).
#'
#' A table whose widths cannot be worked out is measured whole instead,
#' which is exact and slower: one with a `"tabtibble_widths"` value, or in a
#' document with a `column-gutter` for tables or with insets that are not
#' lengths. A raw cell that is a `table.cell` of its own is read as its body
#' when it only styles itself (`fill`, `stroke`, `align`). One that sets
#' something that can change its size (an inset) is also read as its body,
#' as a lower bound: its table, a plain table too, is decided from what can
#' be read of it, so a table too wide even so moves on through the steps,
#' and what cannot be known is taken to fit. One that spans rows or columns
#' leaves the others' columns unknown: its table fits where none of its
#' topic columns is a column (as the `"auto"` topic layout takes such a
#' table), nothing more of it being checked. The record of such tables says
#' `none` for whether they overrun: not checked.
#'
#' A word is taken whole: a column narrower than the longest word of its
#' values does not pass, also where the document hyphenates (Quarto's
#' template justifies text, and Typst then hyphenates words in cells), so a
#' table can go to the flipped page that Typst could have kept by
#' hyphenating. Numbers do not wrap, so a table of numbers too wide for the
#' page goes to the flipped page rather than being squeezed. The cells of a
#' raw column are markup and have no words that can be checked; only the
#' column's name is.
#'
#' Each wrapper says what it decided, in one element of metadata that shows
#' nothing (`query(<tabtibble-page>)` in Typst): the layout asked for, the
#' step taken, whether step 1 was taken by the one-page rule although a
#' table was over the wrap limit (`one-page`), the orientation, and for each
#' table its caption, its form and whether it overruns (only the last resort
#' lets a column or a heading line overrun).
#'
#' What stays as it is, or cannot be done:
#'
#' * A table too wide even for the flipped page with every topic column in
#'   the heading line is the last resort: its content overruns.
#' * Typst turns whole pages. A wrapper that turns the page starts its
#'   tables on a new page and ends them on their own, so the page before
#'   them can end early and the text after them starts a new page; a
#'   footnote can be alone on the last turned page.
#' * The turned pages have the document's page header, footer and page
#'   numbers, laid out across their long side. The PDF has pages of that
#'   shape, not portrait pages turned by the viewer; printing them on
#'   portrait paper depends on the printer turning them.
#' * The tables' captions stay with their tables; footnotes stay with them
#'   only when they are given in `tab_suffix`, inside the wrapper.
#' * A PDF/UA-1 document with turned pages compiles under Typst 0.14.2 and
#'   0.15.1; it has not been checked with a validator.
#' * Deciding costs compile time only where a table is narrowed. Measured on
#'   US letter with Quarto's margins and 11pt text, a listing of a subject,
#'   a time, four numbers and a comment, with the subject as a topic column
#'   (`"auto"`) or as a plain column, compiled in (median of three, without
#'   the wrapper and with it; a comment of up to three words does not wrap
#'   and the tables stay portrait, one of up to fourteen wraps and they go
#'   landscape):
#'
#'   | Table, rows | Typst 0.15.1 | Typst 0.14.2 |
#'   |---|---|---|
#'   | topic column, does not wrap, 300 | 0.98 s, 1.01 s | 1.44 s, 1.43 s |
#'   | topic column, wraps, 300 | 1.11 s, 1.15 s | 1.56 s, 1.45 s |
#'   | plain, does not wrap, 300 | 0.66 s, 0.73 s | 1.01 s, 1.12 s |
#'   | plain, wraps, 300 | 0.66 s, 0.86 s | 1.12 s, 1.34 s |
#'   | topic column, does not wrap, 3,000 | 7.5 s, 7.0 s | 8.7 s, 9.6 s |
#'   | topic column, wraps, 3,000 | 8.3 s, 8.7 s | 10.1 s, 8.4 s |
#'   | plain, does not wrap, 3,000 | 3.4 s, 4.1 s | 3.3 s, 4.7 s |
#'   | plain, wraps, 3,000 | 3.6 s, 5.2 s | 3.9 s, 4.5 s |
#'
#'   A table with topic columns costs about nothing more, as the wrapper
#'   decides its form in place of `"auto"`; a plain table up to about a half
#'   more. The times under 0.14.2 are from another, busier machine.
#'
#' @param x The `tab_list` object to print
#' @param ... passed to `print_fun`
#' @param caption The caption for each table as a character vector
#' @param label Character vector of Quarto labels (without the `tbl-`
#'   prefix), one per table, matching `x` in length. `NULL` (the default)
#'   derives a label from each caption via `derive_label()`.
#' @param topic_cols A list the same length as `x`, each element a character
#'   vector of column names whose values group the rows and repeat on each
#'   page (used only by the `"typst"` backend; see `render_typst_table()`); `NULL`
#'   (the default) is treated as an empty vector for every table. Before a
#'   table using the `"typst"` backend, Typst rules are emitted ahead of the
#'   table's own crossref div that let its figure break across pages and keep
#'   its caption on the page of its first rows, never alone at the foot of a
#'   page -- see `emit_typst_figure_rules()`.
#' @param print_fun Override the default printing using `print_tabtibble`. If
#'   provided it is a function taking arguments of `x` (one data.frame to
#'   print), `caption` (the caption for that data.frame), and `...`.
#' @param tab_prefix,tab_suffix Any text to add before/after each figure (`NULL`
#'   to omit). `tab_suffix` can also be one string for each table, such as
#'   each table's footnotes; with `typst_page` it is inside the wrapper, on
#'   the pages of the tables.
#' @param typst_page How the tables choose the orientation of their pages,
#'   once for all of them: `"none"` (the default, `NULL` too), `"auto"`,
#'   `"portrait"` or `"landscape"`. Used only under Quarto with the `"typst"`
#'   backend; with any other backend it does nothing. Other than `"none"`,
#'   the tables must be printed at the top level of the document, not inside
#'   any container, or a table that turns the page stops the document (see
#'   the section on page orientation, and `typst_top_level`).
#' @param typst_page_limit The wrap limit of `"auto"`: a single positive
#'   number, or `NULL` (the default) for the ratio of the heights of the
#'   text on the page as it is and on the page flipped. It applies only to
#'   tables that together are taller than one page (see the section on page
#'   orientation); to turn a shorter table, ask for `"landscape"`.
#' @param typst_top_level `TRUE` (the default) when the tables are printed
#'   at the top level of the document; `FALSE` makes `typst_page` `"none"`,
#'   with a message, where a caller cannot promise that.
#' @returns With `tabtibble.knitr.auto.asis` `TRUE` (the default), a
#'   `knitr::asis_output()` character value holding the rendered markdown.
#'   With it `FALSE`, `x` invisibly (the markdown is written with `cat()`
#'   as a side effect instead).
#' @family knitters
#' @export
knit_print.tab_list <- function(x, ..., caption, label = NULL, topic_cols = NULL, print_fun = NULL, tab_prefix = NULL, tab_suffix = "\n\n",
                                typst_page = NULL, typst_page_limit = NULL, typst_top_level = TRUE) {
  stopifnot(length(x) == length(caption))
  page <- resolve_typst_page(typst_page)
  limit <- resolve_typst_page_limit(typst_page_limit)
  if (!is.logical(typst_top_level) || length(typst_top_level) != 1 || is.na(typst_top_level)) {
    stop("`typst_top_level` must be a single TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(tab_suffix) && !(length(tab_suffix) %in% c(1L, length(x)))) {
    stop("`tab_suffix` must be NULL, a single string, or one string for each table.", call. = FALSE)
  }
  if (!is.null(tab_suffix) && !is.character(tab_suffix)) {
    stop("`tab_suffix` must be NULL, a single string, or one string for each table.", call. = FALSE)
  }
  suffix <- if (is.null(tab_suffix)) NULL else rep_len(tab_suffix, length(x))
  if (is.null(label)) {
    label <- vapply(caption, derive_label, character(1))
  } else {
    stopifnot(length(x) == length(label))
  }
  if (anyDuplicated(label)) {
    stop("`label` values must be unique.", call. = FALSE)
  }
  if (is.null(topic_cols)) {
    topic_cols <- replicate(length(x), character(0), simplify = FALSE)
  } else {
    stopifnot(length(x) == length(topic_cols))
  }

  render <- function() {
    backend <- getOption("tabtibble.backend", "markdown")
    mode <- detect_render_mode()
    wrapped <- typst_page_wrapped(x, page, mode, backend, print_fun, typst_top_level)
    if (wrapped) {
      parts <- lapply(seq_along(x), function(idx) .typst_table_parts(x[[idx]], topic_cols[[idx]], caption[[idx]]))
      cat("```{=typst}\n", sep = "")
      cat(.typst_page_open(parts, as.list(paste0("tbl-", label)), page, limit), sep = "\n")
      cat("\n```\n\n")
    }
    for (idx in seq_along(x)) {
      if (!is.null(tab_prefix)) {
        cat(tab_prefix)
      }
      if (identical(mode, "quarto")) {
        if (is.null(print_fun) && identical(backend, "typst") && is.data.frame(x[[idx]])) {
          emit_typst_figure_rules()
        }
        cat("::: {#tbl-", label[[idx]], "}\n\n", sep = "")
      }
      if (wrapped) {
        cat("```{=typst}\n", .typst_page_slot(idx), "\n```", sep = "")
      } else if (is.null(print_fun)) {
        print_tabtibble(x = x[[idx]], caption = caption[[idx]], topic_cols = topic_cols[[idx]], ...)
      } else {
        print_fun(x = x[[idx]], caption = caption[[idx]], ...)
      }
      if (identical(mode, "quarto")) {
        cat("\n", escape_typst(as.character(caption[[idx]])), "\n\n:::\n", sep = "")
      }
      if (!is.null(suffix)) {
        cat(suffix[[idx]])
      }
    }
    if (wrapped) {
      cat("\n\n```{=typst}\n", .typst_page_close(), "\n```\n\n", sep = "")
    }
  }

  if (isTRUE(getOption("tabtibble.knitr.auto.asis", TRUE))) {
    text <- paste(utils::capture.output(render()), collapse = "\n")
    return(knitr::asis_output(text))
  }

  if (!identical(knitr::opts_current$get("results"), "asis")) {
    warning(
      "`tab_list` printing usually requires `results='asis'` on the chunk header, ",
      "unless `options(tabtibble.knitr.auto.asis = TRUE)` (the default) is set"
    )
  }
  render()
  invisible(x)
}
