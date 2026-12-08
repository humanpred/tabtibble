# What a compiled table with topic columns must show, read from the PDF's
# words and their positions (`pdftools::pdf_data()`, see
# `compile_typst_table()` in helper-quarto.R). The rules are written here on
# their own, from the data, and not taken from the code under test.
#
# A fixture table has a last column `id` of unique one-word values, so a row
# is found on its page by its id.

# The words of a cell's display text.
topic_words <- function(text) {
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  words[nzchar(words)]
}

# A topic value as the table shows it: `.format_typst_cell()` is the
# package's formatting of a cell (a missing value is empty).
topic_text <- function(d, col, i) {
  .format_typst_cell(d[[col]][i])
}

# Whether each row starts a group, at each topic level: its value, or the
# value of any outer level, differs from the row above (a missing value is
# a value).
topic_starts <- function(d, topic_cols) {
  starts <- matrix(TRUE, nrow = nrow(d), ncol = length(topic_cols))
  above <- rep(FALSE, nrow(d))
  for (lvl in seq_along(topic_cols)) {
    value <- as.character(d[[topic_cols[[lvl]]]])
    same <- c(FALSE, (value[-1] == value[-nrow(d)] & !is.na(value[-1]) & !is.na(value[-nrow(d)])) |
      (is.na(value[-1]) & is.na(value[-nrow(d)])))
    starts[, lvl] <- !same | above
    above <- starts[, lvl]
  }
  starts
}

# No two words of a page may overlap: a value that ran out of its column or
# its row lies over its neighbour.
expect_no_overlap <- function(page) {
  if (nrow(page) < 2) {
    return(invisible(NULL))
  }
  pairs <- utils::combn(nrow(page), 2)
  a <- page[pairs[1, ], ]
  b <- page[pairs[2, ], ]
  over_x <- pmin(a$x + a$width, b$x + b$width) - pmax(a$x, b$x)
  over_y <- pmin(a$y + a$height, b$y + b$height) - pmax(a$y, b$y)
  overlapping <- over_x > 0.5 & over_y > 0.5
  expect_identical(paste(a$text[overlapping], b$text[overlapping]), character(0))
}

# The parts of the pages that hold rows, each with the indices of its rows:
# a page, or with `column_breaks` (x positions, in points) each column of a
# page, left to right.
topic_segments <- function(pages, d, column_breaks = numeric(0)) {
  segments <- list()
  for (page in pages) {
    column <- findInterval(page$x, column_breaks)
    for (part in split(page, column)) {
      rows <- which(d$id %in% part$text)
      if (length(rows) > 0) {
        segments[[length(segments) + 1]] <- list(words = part, rows = rows)
      }
    }
  }
  segments
}

# Expect every line of a compiled table to be exactly what the topic rules
# give. For tables where no cell wraps: a line is the words at one height.
#
# On each page (or page column), under the column header:
# * a topic column shown as a column has its value on the row that starts
#   its group and on the first row of the page, and nowhere else; on the
#   first row of the page it is followed by the mark, unless that row
#   starts the group or the value has nothing to show (a mark stands on its
#   value's last line, and such a value has none);
# * the topic columns in the heading line have one line above the row that
#   starts their group and above the first row of the page, there followed
#   by the mark, once, unless that row starts the group.
#
# @param pages `pdftools::pdf_data()` of the PDF.
# @param d The table, with its `id` column last.
# @param topic_cols The topic columns, outer to inner.
# @param heading How many of the outermost topic columns are in the heading
#   line.
# @param continued The continuation mark that the repeats show: `""` for a
#   table without one, and for one whose repeats have no room for theirs.
# @param labels Whether the heading line names each value's column.
# @param column_breaks See `topic_segments()`.
# @returns The number of rows on each page (or page column), invisibly.
expect_topic_lines <- function(pages, d, topic_cols, continued, heading = 0L, labels = FALSE,
                               column_breaks = numeric(0)) {
  starts <- topic_starts(d, topic_cols)
  in_line <- seq_len(heading)
  in_columns <- setdiff(seq_along(topic_cols), in_line)
  data_cols <- setdiff(names(d), topic_cols)
  mark <- topic_words(continued)
  segments <- topic_segments(pages, d, column_breaks)
  rows_seen <- integer(0)
  for (segment in segments) {
    expected <- list(unlist(lapply(c(topic_cols[in_columns], data_cols), topic_words)))
    for (k in seq_along(segment$rows)) {
      i <- segment$rows[[k]]
      if (heading > 0 && (starts[i, heading] || k == 1)) {
        values <- vapply(topic_cols[in_line], function(col) topic_text(d, col, i), character(1))
        values[!nzchar(gsub("[ 	 ]", "", values))] <- "(blank)"
        values[vapply(topic_cols[in_line], function(col) is.na(d[[col]][i]), logical(1))] <- "(missing)"
        if (labels) {
          values <- paste0(topic_cols[in_line], ": ", values)
        }
        expected[[length(expected) + 1]] <- c(topic_words(paste(values, collapse = ", ")), if (!starts[i, heading]) mark)
      }
      line <- character(0)
      for (lvl in in_columns) {
        if (starts[i, lvl] || k == 1) {
          value <- topic_words(topic_text(d, topic_cols[[lvl]], i))
          line <- c(line, value, if (!starts[i, lvl] && length(value) > 0) mark)
        }
      }
      for (col in data_cols) {
        line <- c(line, topic_words(topic_text(d, col, i)))
      }
      expected[[length(expected) + 1]] <- line
    }
    words <- segment$words[order(segment$words$y, segment$words$x), ]
    actual <- unname(split(words$text, words$y))
    expect_identical(actual, expected)
    rows_seen <- c(rows_seen, segment$rows)
  }
  # Every row is there, once, in order.
  expect_identical(rows_seen, seq_len(nrow(d)))
  for (page in pages) {
    expect_no_overlap(page)
  }
  invisible(vapply(segments, function(segment) length(segment$rows), integer(1)))
}

# Expect each topic column of a compiled table to show its values where the
# topic rules put them, for tables whose topic values wrap: the words in the
# column's part of the page, top to bottom, are those of the values shown,
# and each shown value starts at the height of its row.
#
# @inheritParams expect_topic_lines
# @param bottom Where the page's bottom margin starts, in points from the top.
# @returns The number of rows on each page, invisibly.
expect_topic_column_words <- function(pages, d, topic_cols, continued, bottom = Inf) {
  starts <- topic_starts(d, topic_cols)
  mark <- topic_words(continued)
  # The column after the topic columns, which must be left-aligned (not
  # numeric) for its header to mark where it starts.
  next_col <- setdiff(names(d), topic_cols)[[1]]
  segments <- topic_segments(pages, d)
  rows_seen <- integer(0)
  for (segment in segments) {
    words <- segment$words
    # Where each column starts: at its header, a single word.
    header_y <- min(words$y)
    left <- vapply(
      c(topic_cols, next_col),
      function(col) min(words$x[words$y == header_y & words$text == col]),
      numeric(1)
    )
    for (lvl in seq_along(topic_cols)) {
      in_band <- words$y > header_y & words$x >= left[[lvl]] - 1 & words$x < left[[lvl + 1]] - 1 &
        !(words$text %in% d$id)
      band <- words[in_band, ]
      band <- band[order(band$y, band$x), ]
      expected <- character(0)
      for (k in seq_along(segment$rows)) {
        i <- segment$rows[[k]]
        if (starts[i, lvl] || k == 1) {
          # Every value of these tables has words to show.
          shown <- c(topic_words(topic_text(d, topic_cols[[lvl]], i)), if (!starts[i, lvl]) mark)
          # The value starts on its row's line.
          row_y <- words$y[words$text == d$id[[i]]]
          expect_true(any(band$text == shown[[1]] & abs(band$y - row_y) < 1.5))
          expected <- c(expected, shown)
        }
      }
      expect_identical(band$text, expected)
    }
    # A row ends with its cell's bottom inset (5pt) under its text, so text
    # within 3pt of the margin belongs to a row that runs past it.
    expect_lte(max(words$y + words$height), bottom - 3)
    rows_seen <- c(rows_seen, segment$rows)
  }
  expect_identical(rows_seen, seq_len(nrow(d)))
  for (page in pages) {
    expect_no_overlap(page)
  }
  invisible(vapply(segments, function(segment) length(segment$rows), integer(1)))
}

# The words of the line at height `y` of a page, left to right.
line_at <- function(page, y) {
  line <- page[page$y == y, ]
  line$text[order(line$x)]
}

# The words of the first line under the column header of a page.
first_row_line <- function(page) {
  line_at(page, sort(unique(page$y))[[2]])
}

# The words of the line of the row with the given id.
row_line <- function(page, id) {
  line_at(page, page$y[page$text == id])
}

# Where each row of a compiled document is: its page and the position of its
# id. A compiler warning or error fails the test.
row_places <- function(lines, ids) {
  compiled <- compile_typst(lines)
  expect_silent_typst_compile(compiled)
  places <- lapply(seq_along(compiled$pages), function(p) {
    page <- compiled$pages[[p]]
    rows <- page[page$text %in% ids, ]
    data.frame(page = rep(p, nrow(rows)), id = rows$text, x = rows$x, y = rows$y)
  })
  do.call(rbind, places)
}

# A text as a PDF's words give it back: the words, one space between them.
squish <- function(x) {
  trimws(gsub("[[:space:]]+", " ", x))
}

# The text of the line at height `y`, without the words in `drop`.
line_text <- function(page, y, drop = character(0)) {
  words <- line_at(page, y)
  paste(words[!(words %in% drop)], collapse = " ")
}

# The lines of a page that are neither the column header nor a row: its
# heading lines, top to bottom.
heading_lines <- function(page, ids) {
  heights <- sort(unique(page$y))[-1]
  lines <- vapply(heights, function(y) line_text(page, y), character(1))
  lines[!vapply(heights, function(y) any(page$text[page$y == y] %in% ids), logical(1))]
}

# Where every word of a compiled document is: its page, and its place on it,
# top to bottom and left to right.
#
# @param pages `pdftools::pdf_data()` of the PDF.
# @param drop Words to leave out (a continuation mark, to compare a
#   document with the one without marks).
word_places <- function(pages, drop = character(0)) {
  places <- lapply(seq_along(pages), function(p) {
    page <- pages[[p]]
    page <- page[order(page$y, page$x), ]
    page <- page[!(page$text %in% drop), ]
    data.frame(page = rep(p, nrow(page)), text = page$text, x = page$x, y = page$y)
  })
  do.call(rbind, places)
}

# The number of lines of a compiled document that have any of `words`: a
# text of these words that wraps has a line more.
lines_with <- function(pages, words) {
  places <- word_places(pages)
  nrow(unique(places[places$text %in% words, c("page", "y")]))
}

# A document of one table with topic columns, with the table told which of
# its rows start a page by the test and not by where its rows are: every
# row (each cell that can show a repeat then shows it), or none.
#
# @param src Typst source lines; the line that asks where the rows are must
#   be there once.
# @param shown Whether every row is said to start a page.
tell_repeats <- function(src, shown) {
  asks <- grep("^  let starts = tabtibble-topic-starts\\(id, [0-9]+\\)$", src)
  expect_identical(length(asks), 1L)
  rows <- sub("^  let starts = tabtibble-topic-starts\\(id, ([0-9]+)\\)$", "\\1", src[asks])
  src[asks] <- if (shown) sprintf("  let starts = range(%s).map(row => true)", rows) else "  let starts = ()"
  src
}

# The part of each page that one of several tables in a document has: from
# the table's column header on that page down to the next column header of
# another table, or to the page's end.
#
# @param pages `pdftools::pdf_data()` of the PDF.
# @param header A word that only this table's column header has.
# @param others Such a word for each of the other tables.
# @returns `pages`, each with only the table's words (none where the table
#   is not on the page).
table_parts <- function(pages, header, others) {
  lapply(pages, function(page) {
    top <- page$y[page$text == header]
    if (length(top) == 0) {
      return(page[0, ])
    }
    below <- page$y[page$text %in% others & page$y > top]
    page[page$y >= top & page$y < min(below, Inf), ]
  })
}

# Which pages have rows of a table.
pages_with <- function(pages, d) {
  vapply(pages, function(page) any(d$id %in% page$text), logical(1))
}

# A document that compiles only when the width of a table as the package
# measures it is the width of the whole table measured. It prints that
# width, and whether the package measured it from the table's cells
# ("cells") or had to measure the table whole ("whole"): the source of a
# table that asks for room for its marks, up to where the table is called,
# and then both measures of the table it asks with.
typst_width_check <- function(x, topic_cols, ...) {
  src <- typst_table_document(x, topic_cols, ...)
  from <- which(src == "  let claim = tabtibble-topic-width(tabtibble-topic-table(")
  to <- which(src == "  )) + 0.01pt <= size.width")
  call <- grep("^#layout\\(size => ", src)
  expect_identical(c(length(from), length(to), length(call)), c(1L, 1L, 1L))
  c(
    src[seq_len(call - 1)],
    "#context {",
    "  let whole = tabtibble-topic-table(",
    src[(from + 1):(to - 1)],
    "  )",
    "  let measured = measure(whole).width",
    "  let width = tabtibble-topic-width(whole)",
    "  assert(",
    "    calc.abs(measured - width) < 0.0001pt,",
    "    message: \"the whole table is \" + repr(measured) + \" wide and was measured as \" + repr(width),",
    "  )",
    "  [width #measured #if tabtibble-topic-cells(whole) == none [whole] else [cells]]",
    "}",
    "])"
  )
}

# Expect the width of a table as the package measures it to be that of the
# whole table measured, to be `width` as Typst prints a length (in points,
# to the hundredth), and to have been measured `from` the table's "cells"
# or from the "whole" table.
expect_table_width <- function(x, topic_cols, width, from, ...) {
  compiled <- compile_typst(typst_width_check(x, topic_cols, ...))
  expect_silent_typst_compile(compiled)
  # One line of three words, left to right.
  expect_identical(compiled$pages[[1]]$text[order(compiled$pages[[1]]$x)], c("width", width, from))
}

# Typst source that prints, on a page of its own after a document, what
# each table with topic columns says of its form (the metadata labelled
# `tabtibble-topic-form`): for the k-th table the words "Fk-asked=",
# "Fk-heading=" and "Fk-columns=", each followed by the layout asked for or
# by the names of the topic columns, joined by "+".
typst_forms_page <- c(
  "#set page(width: auto, height: auto, margin: 1cm, columns: 1)",
  "#context for (index, record) in query(<tabtibble-topic-form>).enumerate(start: 1) {",
  "  let joined(names) = if names.len() == 0 { \"\" } else { names.join(\"+\") }",
  "  let key = \"F\" + str(index) + \"-\"",
  "  [#(key + \"asked=\" + joined(record.value.asked)) #(key + \"heading=\" + joined(record.value.heading))",
  "    #(key + \"columns=\" + joined(record.value.columns))]",
  "  linebreak()",
  "}"
)

# Compile a document, and read the form of each of its tables with topic
# columns from what the tables say of themselves. A compiler warning or
# error fails the test.
#
# @param lines Typst source lines; the topic columns of its tables must
#   have names of one word.
# @returns A list of `pages` (`pdftools::pdf_data()` of the document's own
#   pages) and `forms`: a data.frame with a row for each table, in the
#   document's order, of the layout `asked` for and the names of the topic
#   columns in the `heading` line and of those shown as `columns`, each
#   joined by "+".
compile_typst_forms <- function(lines) {
  compiled <- compile_typst(c(lines, typst_forms_page))
  expect_silent_typst_compile(compiled)
  n_pages <- length(compiled$pages)
  said <- compiled$pages[[n_pages]]$text
  pattern <- "^F([0-9]+)-(asked|heading|columns)=(.*)$"
  expect_true(all(grepl(pattern, said)))
  said <- data.frame(
    table = as.integer(sub(pattern, "\\1", said)),
    field = sub(pattern, "\\2", said),
    value = sub(pattern, "\\3", said)
  )
  said <- said[order(said$table), ]
  list(
    pages = compiled$pages[-n_pages],
    forms = data.frame(
      asked = said$value[said$field == "asked"],
      heading = said$value[said$field == "heading"],
      columns = said$value[said$field == "columns"]
    )
  )
}

# The layout that has the `form` outermost of `n` topic columns in the
# heading line and the others as columns.
form_layout <- function(form, n) {
  rep(c("header", "column"), times = c(form, n - form))
}
