# The "typst" backend: a hand-written raw Typst `#table(...)` (no new
# dependency). A `topic_cols` group's values are printed once for the group
# and again at the top of each page the group continues onto, each topic
# column in one of two places, both verified against Typst 0.14.2 and
# 0.15.1:
#
# * "column" reproduces LaTeX's TopicLongTable: the topic column stays a
#   column at the left of the table, and its value is printed in the group's
#   first row and in the first row of each page (or page column) the group
#   continues onto. Typst has no table element that does this, so each topic
#   cell decides for itself, from where it and the cell above it were laid
#   out (see `.typst_topic_column_defs()`).
# * "header" writes the value in the heading line above the group's rows, a
#   `table.header(level: 2, ...)` row, which Typst repeats under the column
#   header (see `.typst_topic_line_defs()` for how a repeat is marked).

# The definition of the continuation mark, which the functions of the topic
# columns and of the heading line both use.
#
# @param continued The escaped continuation mark, or `""` for none. It
#   follows a repeated value after a space.
# @returns One line of Typst source.
# @keywords internal
.typst_topic_continued_def <- function(continued) {
  sprintf("#let tabtibble-topic-continued = [%s]", if (nzchar(continued)) paste0(" ", continued) else "")
}

# The Typst functions behind the mark of a repeated heading line, written
# before each table that has a heading line and a mark.
#
# Typst repeats a `table.header` row as it is, so the row has to find out
# for itself whether it is a repeat. Each heading line has the number of its
# group, and a state holds the number of the line laid out last: a line that
# finds its own number there is a repeat (`tabtibble-topic-line`). The state
# is cleared before the table, so that a table's first line is never taken
# for a repeat of a line of the table before it.
#
# As in a topic column, what a line shows cannot change the layout it was
# decided from: every line has the mark in the flow, hidden, and a repeat
# places the visible mark exactly over it (after a hidden copy of the line's
# text, which puts it there also where the line wraps). So the room for the
# mark is the same on every page, and a repeat cannot wrap where the first
# line did not. The repeat's mark is a PDF artifact, as the repeated header
# row it stands in is.
#
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_line_defs <- function() {
  c(
    "#let tabtibble-topic-line-shown = state(\"tabtibble-topic-line-shown\", none)",
    "#let tabtibble-topic-line(group, body) = {",
    "  context if tabtibble-topic-line-shown.get() == group {",
    "    place(top + left, pdf.artifact(hide(body) + strong(tabtibble-topic-continued)))",
    "  }",
    "  tabtibble-topic-line-shown.update(group)",
    "  body",
    "  hide(strong(tabtibble-topic-continued))",
    "}",
    "#tabtibble-topic-line-shown.update(none)"
  )
}

# The Typst functions behind the "column" topic layout, written before each
# table that uses it.
#
# A topic cell records where it was laid out (`tabtibble-topic-mark`) in a
# per-column state, so the cell below it can tell whether it starts a new
# page or page column (`tabtibble-topic-moved`: another page, or higher up
# the same page). The two kinds of cell:
#
# * `tabtibble-topic-first`, a group's first row: the value.
# * `tabtibble-topic-more`, every other row: the value hidden, and over it
#   the value again, visible, when the cell starts a page.
#
# Typst lays a document out repeatedly until what `context` reads stops
# changing, gives up after five passes, and then writes a wrong PDF with
# only a warning. So what a cell shows must never change the layout it was
# decided from. That holds by construction, not by the values being short:
#
# * The content a `-more` cell has in the flow is the same whatever it
#   shows: the hidden value. The visible repeat is placed out of the flow,
#   exactly over the hidden one, and takes no space. So every row of a group
#   is as tall as its topic value, also where the value wraps.
# * Every topic cell is one unbreakable block. Typst then never splits a row
#   across pages because of its topic cell (it moves the row), so the repeat
#   and the hidden value under it are always in one piece on one page.
#   (Without this the two are not interchangeable: Typst breaks a row whose
#   cell holds only hidden lines differently from one with visible lines.)
#
# Two things Typst cannot lay out right are refused with a compile error
# that says what to do, instead of running off the page or over the next
# column:
#
# * a topic value that runs past the page's bottom margin: Typst moves an
#   unbreakable block that does not fit what is left of a page to the top
#   of the next, and lets one that does not fit there either run off it
#   (`tabtibble-topic-fits`, in a group's first cell and in a cell that
#   starts a page, compares where the cell is on its page and the height of
#   its value, at the width its column got, with the page's height less its
#   bottom margin and less the cell's bottom inset, which the row needs
#   under the value; a page of automatic height has no bottom to run past);
# * a topic column narrower than the longest word of its values or of the
#   mark, as Typst lets a word that does not fit its column run over the
#   next one (`tabtibble-topic-head`, in the column's header cell, checks
#   the words; a word is what stands between spaces, and a topic cell does
#   not hyphenate, whatever the document does, so that a word is one piece
#   in every document).
#
# Each check tries the value alone first and then with the mark, and says
# which of the two does not fit: when only the mark is in the way, a shorter
# mark or none is the first thing the message offers. A message names the
# table by its caption when it has one, and says that the other columns
# take the table's whole width instead of printing a width below zero.
#
# The repeated value is a PDF artifact, like a repeated table header: a
# screen reader reads each value once, in its group's first row.
#
# The mark is part of the hidden value of every cell that could show a
# repeat (the last line of `tabtibble-topic-more`), and its words are among
# those a column must have room for (`mark_words`), so a topic column that
# can repeat a value takes the width, and its rows the height, of the
# marked value on every page, whether or not anything is repeated: a repeat
# cannot wrap where the value it repeats did not.
#
# @param continued The escaped continuation mark, or `""` for none. It
#   follows a repeated value.
# @param topic_cols The names of the topic columns shown as columns, for
#   the error messages.
# @param words The words each column's values need room for, one string of
#   Typst source per column (see `.typst_topic_words()`).
# @param mark_words The words of the mark that each column needs room for,
#   likewise: those of the mark for a column that can repeat a value, none
#   for one that cannot.
# @param caption The table's caption, for the error messages, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_column_defs <- function(continued, topic_cols, words, mark_words, caption = NULL) {
  where <- if (is.null(caption)) "" else paste0("in the table \"", caption, "\", ")
  c(
    .typst_topic_continued_def(continued),
    sprintf("#let tabtibble-topic-where = %s", .typst_string(where)),
    sprintf("#let tabtibble-topic-names = (%s)", paste0(.typst_string(topic_cols), ",", collapse = " ")),
    "#let tabtibble-topic-words = (",
    paste0("  ", words, ","),
    ")",
    "#let tabtibble-topic-mark-words = (",
    paste0("  ", mark_words, ","),
    ")",
    "#let tabtibble-topic-at(level) = state(\"tabtibble-topic-at-\" + str(level), none)",
    "#let tabtibble-topic-mark(level) = context tabtibble-topic-at(level).update(here().position())",
    "#let tabtibble-topic-moved(level) = {",
    "  let prev = tabtibble-topic-at(level).get()",
    "  let pos = here().position()",
    "  prev == none or prev.page != pos.page or pos.y < prev.y",
    "}",
    "#let tabtibble-topic-fits(level, body, marked) = place(top + left, layout(size => context {",
    "  let (width, height) = if page.flipped { (page.height, page.width) } else { (page.width, page.height) }",
    "  if height != auto {",
    "    let margin = page.margin",
    "    if type(margin) == dictionary { margin = margin.at(\"bottom\", default: auto) }",
    "    if margin == auto { margin = 2.5 / 21 * if width == auto { height } else { calc.min(width, height) } }",
    "    let margin = 0% + margin",
    "    let inset = table.inset",
    "    if type(inset) == dictionary { inset = inset.bottom }",
    "    let room = (height - margin.ratio * height - margin.length.to-absolute() - (0% + inset).length.to-absolute()",
    "      - here().position().y)",
    "    let column = \"tabtibble: \" + tabtibble-topic-where + \"a value of the topic column \" + repr(tabtibble-topic-names.at(level - 1))",
    "    let ways = \"give the table more width, or put topic columns in the heading line (the table's tabtibble_topic_layout attribute)\"",
    "    let alone = measure(width: size.width, body).height",
    "    assert(alone <= room + 0.01pt, message: column + \" is too tall for the page. A topic value is kept in one\"",
    "      + \" piece: this one needs \" + repr(alone) + \" and the page has \" + repr(room) + \" for it. Shorten it, \" + ways",
    "      + \".\")",
    "    if marked {",
    "      let needed = measure(width: size.width, body + tabtibble-topic-continued).height",
    "      assert(needed <= room + 0.01pt, message: column + \", repeated with the continuation mark, is too tall for\"",
    "        + \" the page. A topic value is kept in one piece: with the mark this one needs \" + repr(needed)",
    "        + \" and the page has \" + repr(room) + \" for it. Use a shorter mark or none (tabtibble_topic_continued\"",
    "        + \" = \\\"\\\"), shorten the value, \" + ways + \".\")",
    "    }",
    "  }",
    "}))",
    "#let tabtibble-topic-head(level, body) = {",
    "  place(top + left, layout(size => {",
    "    let column = \"tabtibble: \" + tabtibble-topic-where + \"the topic column \" + repr(tabtibble-topic-names.at(level - 1))",
    "    let has = if size.width > 0pt { \"of \" + repr(size.width) } else {",
    "      \"where the other columns already take the table's whole width\"",
    "    }",
    "    let ways = \"give the table more width, or put topic columns in the heading line (the table's tabtibble_topic_layout attribute)\"",
    "    let value = measure(stack(..tabtibble-topic-words.at(level - 1))).width",
    "    assert(value <= size.width + 0.01pt, message: column + \" is narrower than the longest word of its values,\"",
    "      + \" which needs \" + repr(value) + \" \" + has + \". Shorten it, \" + ways + \".\")",
    "    let mark = measure(stack(..tabtibble-topic-mark-words.at(level - 1))).width",
    "    assert(mark <= size.width + 0.01pt, message: column + \" is narrower than the longest word of the\"",
    "      + \" continuation mark, which needs \" + repr(mark) + \" \" + has + \". Use a shorter mark or none\"",
    "      + \" (tabtibble_topic_continued = \\\"\\\"), \" + ways + \".\")",
    "  }))",
    "  body",
    "}",
    "#let tabtibble-topic-first(level, body) = block(breakable: false, {",
    "  set text(hyphenate: false)",
    "  tabtibble-topic-fits(level, body, false)",
    "  tabtibble-topic-mark(level)",
    "  body",
    "})",
    "#let tabtibble-topic-more(level, body) = block(breakable: false, {",
    "  set text(hyphenate: false)",
    "  context if tabtibble-topic-moved(level) {",
    "    place(top + left, pdf.artifact(body + tabtibble-topic-continued))",
    "    tabtibble-topic-fits(level, body, true)",
    "  }",
    "  tabtibble-topic-mark(level)",
    "  hide(body + tabtibble-topic-continued)",
    "})"
  )
}

# One row's topic cells in the "column" layout.
#
# @param values The row's escaped topic values, outer to inner.
# @param starts Whether the row starts a group at each topic level (a row of
#   `topic_group_changes()`).
# @returns A character vector of Typst cells, one per topic column.
# @keywords internal
.typst_topic_column_cells <- function(values, starts) {
  sprintf("tabtibble-topic-%s(%d)[%s]", ifelse(starts, "first", "more"), seq_along(values), values)
}

# The words of texts, as a Typst array of content: what
# `tabtibble-topic-head` measures to see that a topic column is wide enough
# for its values, and for the mark. A word is what stands between spaces,
# tabs and line ends, where Typst can break a line; a no-break space keeps
# its words together here as it does there.
#
# @param texts Escaped texts: a column's cell texts, or the mark.
# @returns A single string of Typst source; for no words at all, an array
#   of one empty word.
# @keywords internal
.typst_topic_words <- function(texts) {
  words <- unique(unlist(strsplit(texts, "[ \t\r\n\f\v]+")))
  words <- words[nzchar(words)]
  sprintf("(%s)", paste0("[", words, "],", collapse = " "))
}

# A column's cells as Typst markup: each cell's display text, formatted on
# its own (formatting the column as a whole would give numbers a common
# number of decimals) and then escaped, whatever the column's type: a
# number has a `-` that Typst would make a minus sign, and a date has two.
#
# @param x A column.
# @param raw Whether the column's cells are Typst markup already, written
#   as given.
# @returns A character vector, one element per cell.
# @keywords internal
.typst_column_text <- function(x, raw = FALSE) {
  text <- vapply(seq_along(x), function(i) .format_typst_cell(x[i]), character(1))
  if (raw) text else escape_typst(text)
}

# The text of a topic heading line: the topic values, outer to inner.
#
# A value with nothing to show is written as "(missing)" when it is
# missing and as "(blank)" when it is empty or only spaces. In a column, an
# empty cell under the column's name says that; in a line, an empty place
# between commas does not, and a line with nothing in it is not valid Typst
# strong text. The two differ so that a missing and an empty value, which
# are two groups, do not make two lines that read the same.
#
# @param names The escaped names of the topic columns in the line.
# @param values Their escaped values for the group.
# @param labels Whether each value is preceded by its column's name.
# @param missing Whether each value is missing.
# @returns A single string of Typst markup.
# @keywords internal
.typst_topic_line <- function(names, values, labels, missing = rep(FALSE, length(values))) {
  values[.typst_is_blank(values)] <- "(blank)"
  values[missing] <- "(missing)"
  if (labels) {
    values <- paste0(names, ": ", values)
  }
  paste(values, collapse = ", ")
}

# The characters that show nothing: spaces of every kind (the no-break
# space among them, which `trimws()` leaves), line ends, and the control
# and format characters, such as a zero-width space. One definition, for
# every place that asks whether a text has anything to show.
.typst_blank_chars <- "[\\s\\p{Z}\\p{Cc}\\p{Cf}]"

# Whether texts have nothing to show: no character, or only blank ones.
#
# @param x A character vector, without missing values.
# @returns A logical vector.
# @keywords internal
.typst_is_blank <- function(x) {
  !nzchar(.typst_trim(x))
}

# Texts without the blank characters at their start and end.
#
# @param x A character vector.
# @returns `x`, each element trimmed.
# @keywords internal
.typst_trim <- function(x) {
  gsub(sprintf("^%s+|%s+$", .typst_blank_chars, .typst_blank_chars), "", x, perl = TRUE)
}

# A Typst string literal.
#
# @param x A character vector.
# @returns Each element of `x` in double quotes, with its backslashes and
#   double quotes escaped.
# @keywords internal
.typst_string <- function(x) {
  sprintf("\"%s\"", gsub("\"", "\\\"", gsub("\\", "\\\\", x, fixed = TRUE), fixed = TRUE))
}

#' Resolve per-column Typst table alignment
#'
#' @param x A data.frame (the data columns only, i.e. with any `topic_cols`
#'   already removed).
#' @param align `NULL` to use the default (numeric columns right-aligned,
#'   everything else left), or the `"tabtibble_align"` attribute set by the
#'   caller: a character vector of `"left"`/`"right"`/`"center"`, either
#'   named by column or in column order.
#' @returns A character vector of Typst alignment keywords, one per column
#'   of `x`.
#' @keywords internal
resolve_typst_align <- function(x, align = NULL) {
  cols <- names(x)
  if (is.null(align)) {
    return(vapply(x, function(col) if (is.numeric(col)) "right" else "left", character(1)))
  }
  if (!is.null(names(align))) {
    missing_cols <- setdiff(cols, names(align))
    if (length(missing_cols) > 0) {
      stop(
        sprintf("`tabtibble_align` is missing an entry for column(s): %s", paste(sQuote(missing_cols), collapse = ", ")),
        call. = FALSE
      )
    }
    align <- align[cols]
  } else if (length(align) != length(cols)) {
    stop("`tabtibble_align` must be named, or the same length as the number of (non-topic) columns.", call. = FALSE)
  }
  if (!all(align %in% c("left", "right", "center"))) {
    stop("`tabtibble_align` values must be \"left\", \"right\", or \"center\".", call. = FALSE)
  }
  unname(align)
}

# One cell's display text: NA becomes empty (Typst renders an empty cell,
# as `knitr::kable()` does for NA by default), everything else via
# `format()` so numeric columns keep ordinary R formatting.
.format_typst_cell <- function(x) {
  out <- format(x, trim = TRUE, justify = "none")
  out[is.na(x)] <- ""
  out
}

# `#table(...)` column spec cells: `[label]`, `[label], colspan: n` is not
# how Typst positional table cells take extra arguments -- a colspan needs
# `table.cell(colspan: n)[label]`.
.typst_cell <- function(label) {
  sprintf("[%s]", label)
}

.typst_header_cell <- function(label, bold = TRUE) {
  if (bold) sprintf("[*%s*]", label) else sprintf("[%s]", label)
}

#' Resolve per-column Typst column widths
#'
#' @param x A data.frame (the data columns only).
#' @param widths `NULL` for Typst's automatic widths, or the
#'   `"tabtibble_widths"` attribute: Typst track sizes (`"auto"`, a length
#'   such as `"3cm"`, `".5in"`, or `"40%"`, or a fraction such as `"2fr"`),
#'   either all named by column (each column once, no other names) or none
#'   named, in column order.
#' @param n_lead The number of columns written before the data columns
#'   (topic columns shown as columns); each takes its automatic width.
#' @returns The Typst `columns:` value: the number of columns when `widths`
#'   is `NULL`, otherwise a Typst array of track sizes.
#' @keywords internal
resolve_typst_widths <- function(x, widths = NULL, n_lead = 0L) {
  cols <- names(x)
  if (is.null(widths)) {
    return(as.character(length(cols) + n_lead))
  }
  if (!is.character(widths)) {
    stop("`tabtibble_widths` must be a character vector of Typst track sizes.", call. = FALSE)
  }
  width_names <- names(widths)
  if (!is.null(width_names)) {
    if (any(is.na(width_names) | !nzchar(width_names))) {
      stop("`tabtibble_widths` must name every width or none of them.", call. = FALSE)
    }
    dup <- unique(width_names[duplicated(width_names)])
    if (length(dup) > 0) {
      stop(sprintf("`tabtibble_widths` names column(s) more than once: %s", paste(sQuote(dup), collapse = ", ")), call. = FALSE)
    }
    unknown <- setdiff(width_names, cols)
    if (length(unknown) > 0) {
      stop(
        sprintf("`tabtibble_widths` names column(s) that are not data columns: %s", paste(sQuote(unknown), collapse = ", ")),
        call. = FALSE
      )
    }
    missing_cols <- setdiff(cols, width_names)
    if (length(missing_cols) > 0) {
      stop(
        sprintf("`tabtibble_widths` is missing an entry for column(s): %s", paste(sQuote(missing_cols), collapse = ", ")),
        call. = FALSE
      )
    }
    widths <- widths[cols]
  } else if (length(widths) != length(cols)) {
    stop("`tabtibble_widths` must be named, or the same length as the number of (non-topic) columns.", call. = FALSE)
  }
  valid <- !is.na(widths) & grepl("^(auto|([0-9]+(\\.[0-9]+)?|\\.[0-9]+)(pt|mm|cm|in|em|%|fr))$", widths)
  if (!all(valid)) {
    stop(
      sprintf(
        paste(
          "`tabtibble_widths` values must be Typst track sizes (\"auto\", a length such as \"3cm\", \".5in\",",
          "or \"40%%\", or a fraction such as \"2fr\"): %s"
        ),
        paste(sQuote(widths[!valid]), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  sprintf("(%s,)", paste(c(rep("auto", n_lead), unname(widths)), collapse = ", "))
}

#' Resolve the number of leading row-header columns
#'
#' @param x A data.frame (the data columns only).
#' @param header_cols `NULL` (none), or the `"tabtibble_header_cols"`
#'   attribute: the number of leading data columns that label their rows.
#' @returns A single integer, `0` when there are none.
#' @keywords internal
resolve_typst_header_cols <- function(x, header_cols = NULL) {
  if (is.null(header_cols)) {
    return(0L)
  }
  ok <- is.numeric(header_cols) && length(header_cols) == 1 && !is.na(header_cols) &&
    header_cols == round(header_cols) && header_cols >= 0 && header_cols < ncol(x)
  if (!ok) {
    if (ncol(x) == 0) {
      stop("`tabtibble_header_cols` cannot be set on a table whose every column is a topic column.", call. = FALSE)
    }
    stop(
      sprintf(
        "`tabtibble_header_cols` must be a single whole number from 0 to %d (one less than the number of (non-topic) columns).",
        ncol(x) - 1L
      ),
      call. = FALSE
    )
  }
  as.integer(header_cols)
}

#' Resolve whether topic headers name their column
#'
#' @param topic_labels `NULL` (no), or the `"tabtibble_topic_labels"`
#'   attribute: a single `TRUE` or `FALSE`.
#' @returns `TRUE` or `FALSE`.
#' @keywords internal
resolve_typst_topic_labels <- function(topic_labels = NULL) {
  if (is.null(topic_labels)) {
    return(FALSE)
  }
  if (!is.logical(topic_labels) || length(topic_labels) != 1 || is.na(topic_labels)) {
    stop("`tabtibble_topic_labels` must be a single TRUE or FALSE.", call. = FALSE)
  }
  topic_labels
}

#' Resolve where a table shows each of its topic columns
#'
#' @param topic_layout `NULL` (every topic column a column), or the
#'   `"tabtibble_topic_layout"` attribute: `"column"` or `"header"`, either a
#'   single value for all the topic columns or one value for each, named by
#'   topic column or in their order. The `"header"` columns must be the
#'   outermost ones; see `render_typst_table()`.
#' @param topic_cols The topic columns, outer to inner.
#' @returns A character vector of `"column"` and `"header"`, one for each
#'   topic column, the `"header"` values first.
#' @keywords internal
resolve_typst_topic_layout <- function(topic_layout = NULL, topic_cols = character(0)) {
  n_topic <- length(topic_cols)
  if (is.null(topic_layout)) {
    return(rep("column", n_topic))
  }
  ok <- is.character(topic_layout) && length(topic_layout) > 0 && !anyNA(topic_layout) &&
    all(topic_layout %in% c("column", "header"))
  if (!ok) {
    stop(
      "`tabtibble_topic_layout` must be \"column\" or \"header\", once for all the topic columns or once for each.",
      call. = FALSE
    )
  }
  layout_names <- names(topic_layout)
  if (!is.null(layout_names)) {
    if (any(is.na(layout_names) | !nzchar(layout_names))) {
      stop("`tabtibble_topic_layout` must name every value or none of them.", call. = FALSE)
    }
    dup <- unique(layout_names[duplicated(layout_names)])
    if (length(dup) > 0) {
      stop(
        sprintf("`tabtibble_topic_layout` names column(s) more than once: %s", paste(sQuote(dup), collapse = ", ")),
        call. = FALSE
      )
    }
    unknown <- setdiff(layout_names, topic_cols)
    if (length(unknown) > 0) {
      stop(
        sprintf(
          "`tabtibble_topic_layout` names column(s) that are not topic columns: %s",
          paste(sQuote(unknown), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    missing_cols <- setdiff(topic_cols, layout_names)
    if (length(missing_cols) > 0) {
      stop(
        sprintf(
          "`tabtibble_topic_layout` is missing an entry for topic column(s): %s",
          paste(sQuote(missing_cols), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    topic_layout <- unname(topic_layout[topic_cols])
  } else if (length(topic_layout) == 1) {
    topic_layout <- rep(topic_layout, n_topic)
  } else if (length(topic_layout) != n_topic) {
    stop(
      sprintf(
        "`tabtibble_topic_layout` must be a single value, or one value for each of the %d topic column(s), named or in their order.",
        n_topic
      ),
      call. = FALSE
    )
  }
  in_line <- topic_layout == "header"
  # A topic column in the heading line under one that is a column.
  misplaced <- which(in_line[-1] & !in_line[-n_topic]) + 1L
  if (length(misplaced) > 0) {
    stop(
      sprintf(
        paste(
          "`tabtibble_topic_layout` puts the topic column %s in the heading line and %s, which is outside it, in a",
          "column: only the outermost topic columns can be in the heading line (\"header\" values first, then",
          "\"column\")."
        ),
        sQuote(topic_cols[[misplaced[[1]]]]), sQuote(topic_cols[[misplaced[[1]] - 1L]])
      ),
      call. = FALSE
    )
  }
  topic_layout
}

#' Resolve the mark that follows a topic value repeated on a later page
#'
#' @param topic_continued `NULL` (the default mark, `"(continued)"`), or the
#'   `"tabtibble_topic_continued"` attribute: a single string, the mark;
#'   `""` for no mark.
#' @returns The mark, escaped for Typst, or `""` for none.
#' @keywords internal
resolve_typst_topic_continued <- function(topic_continued = NULL) {
  if (is.null(topic_continued)) {
    return("(continued)")
  }
  if (!is.character(topic_continued) || length(topic_continued) != 1 || is.na(topic_continued)) {
    stop("`tabtibble_topic_continued` must be a single string (\"\" for no mark).", call. = FALSE)
  }
  escape_typst(.typst_trim(topic_continued))
}

#' Resolve the caption that names a table in its compile errors
#'
#' @param caption `NULL`, or the table's caption.
#' @returns The caption as a single string, or `NULL` when the table has
#'   none (`NULL`, missing, or nothing but spaces).
#' @keywords internal
resolve_typst_caption <- function(caption = NULL) {
  if (is.null(caption)) {
    return(NULL)
  }
  caption <- as.character(caption)
  if (length(caption) != 1) {
    stop("`caption` must be a single string.", call. = FALSE)
  }
  if (is.na(caption) || .typst_is_blank(caption)) {
    return(NULL)
  }
  caption
}

#' Render a data.frame as a raw Typst table, with optional repeating topic values
#'
#' Emits a fenced `{=typst}` block (which Quarto passes through verbatim)
#' containing a `#table(...)` whose column header repeats
#' (`table.header(repeat: true, ...)`) on every page the table continues
#' onto. A rule (`table.hline()`) closes the column header, so it repeats
#' with it under the header on every page, and another ends the table: the
#' rules frame the data. Without `topic_cols`, this is an ordinary
#' repeating-header table.
#'
#' When `topic_cols` is non-empty, the values of those columns are printed
#' once for each group of rows that shares them, and again at the top of
#' each page the group continues onto; `x` must already be sorted by
#' `topic_cols` (`new_tab_tibble()` checks this). A topic column is shown in
#' one of two places, and the `"tabtibble_topic_layout"` attribute of `x`
#' says which, for all the topic columns at once or for each:
#'
#' * `"column"` (the default) keeps the topic column as a column, at the
#'   left of the table and left-aligned, as LaTeX's TopicLongTable does. A
#'   value is printed in the first row of its group, and in the first row of
#'   each page (or page column) the group continues onto, and nowhere else.
#'   The repeated value is followed by the continuation mark ("S001
#'   (continued)"). Every row that could show a repeat keeps the room its
#'   marked value takes, on every page, so the column is as wide as its
#'   marked values need and a page with a repeat is laid out like one
#'   without. That room is taken whether or not anything is repeated: a
#'   topic column with a group of more than one row is as wide as its
#'   marked values also in a table of one page. Where Typst has to narrow a
#'   topic column, its marked values wrap, between words (a topic value is
#'   not hyphenated), and each row of the table is as tall as its wrapped
#'   marked value. A topic value is kept in one piece on one page. The
#'   table is refused, with a Typst compile error that names the table (by
#'   its caption) and the column, when a topic value is taller than a page
#'   has room for, or when a topic column is narrower than the longest word
#'   of its values or of the mark. The mark alone can therefore make rows
#'   taller or a table refused, on one page as on many: a shorter mark, or
#'   none (`"tabtibble_topic_continued"` of `""`), is the way out then, and
#'   the error says so. Otherwise give the table more width, shorten the
#'   values, or move topic columns to the heading line.
#' * `"header"` puts the topic column in the heading line: one line above
#'   the group's rows with the values of all the topic columns that are in
#'   it, outer to inner, separated by ", " and left-aligned, as a repeating
#'   header row (`table.header(level = 2, ...)`) spanning the table's
#'   columns. These topic columns take no width of their own. A value with
#'   nothing to show is written "(missing)" when it is missing and "(blank)"
#'   when it is empty, as an empty place in a line says nothing (in a
#'   column, an empty cell does). Repeated at the top of a page the group
#'   continues onto, the line ends with the continuation mark, once ("Part:
#'   A, Subject: S001 (continued)"). A heading line is never left alone at
#'   the bottom of a page -- Typst keeps a `table.header` row with at least
#'   the row after it, verified against a render long enough to force the
#'   break. A heading line is never refused, and that is its limit: Typst
#'   lays it out like any header row, so a word in it wider than the table
#'   runs over the table's edge, and a line so tall that it leaves no room
#'   for a row under it on a page runs off the page.
#'
#' The continuation mark is "(continued)". The `"tabtibble_topic_continued"`
#' attribute of `x` gives another, as a single string, or `""` for no mark:
#' a repeated value is then the value alone.
#'
#' The three forms this gives:
#'
#' * every topic column a column: `"column"`, or no attribute;
#' * every topic column in the heading line: `"header"`. The table then
#'   needs at least one column that is not a topic column;
#' * the outermost topic columns in the heading line and the others as
#'   columns, for a table too wide to give every topic column a column: one
#'   value for each topic column, in their order or named by them, such as
#'   `c("header", "column")` or `c(Part = "header", Subject = "column")`.
#'   Only the outermost topic columns can be in the heading line (the
#'   `"header"` values come first); anything else is an error. Under each
#'   new heading line the columns' groups start again, and on a page the
#'   table continues onto both the heading line and the columns' values are
#'   repeated, each with the mark.
#'
#' Other attributes of `x` adjust the table. Those for columns are for the
#' data columns (the columns not in `topic_cols`):
#'
#' * `"tabtibble_align"`: the column alignment; see `resolve_typst_align()`.
#' * `"tabtibble_widths"`: the column widths; see `resolve_typst_widths()`.
#' * `"tabtibble_header_cols"`: the number of leading data columns that
#'   label their rows; a vertical rule (`table.vline()`) separates them from
#'   the other columns.
#' * `"tabtibble_topic_labels"`: `TRUE` for the heading line to show each
#'   topic value as "<column name>: <value>" instead of the value alone, so
#'   the line says what it is ("Part: A, Subject: S001" rather than
#'   "A, S001"). A topic column shown as a column is named in the column
#'   header and does not read it.
#' * `"tabtibble_typst_raw"`: the names of data columns whose cells are
#'   already Typst markup (for example `$r^2$`); they are written as given,
#'   not escaped, so the caller escapes any literal text in them. The other
#'   backends do not read these attributes, so under them (and under the
#'   markdown fallback outside Quarto) a raw column is escaped like any
#'   other and its markup shows literally.
#'
#' Column names, in the column header and in the heading line, are escaped
#' like cell text.
#'
#' @param x A data.frame.
#' @param topic_cols Character vector of column names (outer to inner) whose
#'   values group the rows and repeat on each page, or `character(0)` (the
#'   default) for an ordinary table.
#' @param caption The table's caption, or `NULL`. It is not written with
#'   the table (Quarto's crossref wrapper has it); it names the table in the
#'   compile errors that refuse it.
#' @param ... Unused; present for interface consistency with the other
#'   backends.
#' @returns `NULL`, invisibly; called for the side effect of writing the
#'   rendered table with `cat()`.
#' @keywords internal
render_typst_table <- function(x, topic_cols = character(0), caption = NULL, ...) {
  caption <- resolve_typst_caption(caption)
  raw_cols <- attr(x, "tabtibble_typst_raw", exact = TRUE)
  if (is.null(raw_cols)) {
    raw_cols <- character(0)
  }
  topic_labels <- resolve_typst_topic_labels(attr(x, "tabtibble_topic_labels", exact = TRUE))
  topic_layout <- resolve_typst_topic_layout(attr(x, "tabtibble_topic_layout", exact = TRUE), topic_cols)
  topic_continued <- resolve_typst_topic_continued(attr(x, "tabtibble_topic_continued", exact = TRUE))
  n_topic <- length(topic_cols)
  # The topic columns written in the heading line, and those written as
  # columns before the data columns.
  line_cols <- topic_cols[topic_layout == "header"]
  lead_cols <- topic_cols[topic_layout == "column"]
  n_line <- length(line_cols)
  n_lead <- length(lead_cols)
  data_cols <- setdiff(names(x), topic_cols)
  if (n_line > 0 && n_lead + length(data_cols) == 0) {
    stop(
      "`tabtibble_topic_layout = \"header\"` needs at least one column that is not a topic column.",
      call. = FALSE
    )
  }
  bad_raw <- setdiff(raw_cols, data_cols)
  if (length(bad_raw) > 0) {
    stop(
      sprintf("`tabtibble_typst_raw` names column(s) that are not data columns: %s", paste(sQuote(bad_raw), collapse = ", ")),
      call. = FALSE
    )
  }
  n_col <- length(data_cols)
  align <- c(rep("left", n_lead), resolve_typst_align(x[data_cols], attr(x, "tabtibble_align", exact = TRUE)))
  columns <- resolve_typst_widths(x[data_cols], attr(x, "tabtibble_widths", exact = TRUE), n_lead = n_lead)
  header_cols <- resolve_typst_header_cols(x[data_cols], attr(x, "tabtibble_header_cols", exact = TRUE))
  topic_names <- escape_typst(topic_cols)
  n_row <- nrow(x)
  if (n_row > 0 && n_topic > 0) {
    changes <- topic_group_changes(x, topic_cols)
    topic_values <- lapply(x[topic_cols], .typst_column_text)
  }
  header_cells <- vapply(escape_typst(c(lead_cols, data_cols)), .typst_header_cell, character(1))
  line <- seq_len(n_line)
  lead <- n_line + seq_len(n_lead)

  # The Typst functions of the topic columns are written only where there is
  # a topic cell to call them, and those of the heading line only where
  # there is a heading line and a mark for its repeats.
  topic_cells <- n_row > 0 && n_lead > 0
  marked_lines <- n_row > 0 && n_line > 0 && nzchar(topic_continued)

  cat("```{=typst}\n")
  if (topic_cells) {
    words <- vapply(lead, function(lvl) .typst_topic_words(topic_values[[lvl]]), character(1))
    # A column whose every row starts a group repeats nothing, and so
    # needs no room for the mark.
    mark_words <- vapply(
      lead,
      function(lvl) .typst_topic_words(if (all(changes[, lvl])) character(0) else topic_continued),
      character(1)
    )
    cat(.typst_topic_column_defs(topic_continued, lead_cols, words, mark_words, caption), sep = "\n")
    header_cells[seq_len(n_lead)] <- sprintf("tabtibble-topic-head(%d)%s", seq_len(n_lead), header_cells[seq_len(n_lead)])
  }
  if (marked_lines) {
    if (!topic_cells) {
      cat(.typst_topic_continued_def(topic_continued), "\n", sep = "")
    }
    cat(.typst_topic_line_defs(), sep = "\n")
    # The number of each row's heading-line group.
    line_group <- cumsum(changes[, n_line])
  }
  cat("#table(\n")
  cat("  columns: ", columns, ",\n", sep = "")
  cat("  align: (", paste(align, collapse = ", "), ",),\n", sep = "")
  if (header_cols > 0) {
    cat("  table.vline(x: ", n_lead + header_cols, "),\n", sep = "")
  }
  cat("  table.header(repeat: true, ", paste(header_cells, collapse = ", "), ", table.hline(),),\n", sep = "")

  for (i in seq_len(n_row)) {
    cells <- vapply(data_cols, function(cn) .typst_cell(.typst_column_text(x[[cn]][i], cn %in% raw_cols)), character(1))
    if (n_topic > 0) {
      values <- vapply(topic_values, function(column) column[[i]], character(1))
      # The innermost level of the heading line starts a group whenever any
      # level of it does.
      if (n_line > 0 && changes[i, n_line]) {
        # `align: left` because a spanning cell otherwise takes the
        # alignment of the first column it covers (right, for a numeric
        # column).
        missing <- vapply(topic_cols[line], function(cn) is.na(x[[cn]][i]), logical(1))
        text <- paste0("[*", .typst_topic_line(topic_names[line], values[line], topic_labels, missing), "*]")
        cat(
          "  table.header(level: 2, table.cell(colspan: ", n_lead + n_col, ", align: left",
          if (marked_lines) sprintf(", tabtibble-topic-line(%d)%s)", line_group[[i]], text) else paste0(")", text),
          "),\n",
          sep = ""
        )
      }
      cells <- c(.typst_topic_column_cells(values[lead], changes[i, lead]), cells)
    }
    cat("  ", paste(cells, collapse = ", "), ",\n", sep = "")
  }
  cat("  table.hline(),\n")
  cat(")\n```\n")
  invisible(NULL)
}

# Long raw-Typst tables must be allowed to break across pages: Typst's
# `figure` is non-breakable by default (verified against Typst 0.14.2 --
# without this, a table taller than one page overlaps itself rather than
# continuing onto the next page). This must be emitted as its own top-level
# `{=typst}` block *before* the table's `::: {#tbl-<label>}` div, not
# inside it: a `#show` rule placed inside the div ends up nested inside
# Quarto's own `#figure(...)` call for that div (its content becomes the
# figure's body argument), too late to affect whether that figure itself is
# breakable.
emit_typst_breakable_figure_rule <- function() {
  cat("```{=typst}\n#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)\n```\n\n")
  invisible(NULL)
}
