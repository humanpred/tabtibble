# These tests compile a table's Typst source and read the PDF; see
# helper-quarto.R (`compile_typst_table()`, which fails a test on any
# compiler warning) and helper-typst-topics.R (`expect_topic_lines()` and
# `expect_topic_column_words()`, which hold the rules a page must follow).

# A page that holds the column header and seven one-line rows at 9pt.
seven_row_page <- "#set page(width: 14cm, height: 6.4cm, margin: 0.8cm)"

# A table of one-line rows, one topic column `Subject` whose groups have
# the given sizes.
subject_groups <- function(sizes) {
  n <- sum(sizes)
  data.frame(
    Subject = rep(sprintf("S%02d", seq_along(sizes)), times = sizes),
    time = sprintf("t%d", sequence(sizes)),
    id = sprintf("r%03d", seq_len(n))
  )
}

# A topic value of four lines in a column about 2.5cm wide.
long_value <- function(k) {
  paste0("G", k, " lorem ipsum dolor sit amet consectetur adipiscing")
}

test_that("a topic value repeats on a page that starts on its group's last row, and not after a group that fills a page", {
  skip_typst_compile_tests()
  # Page 1 is filled by the first group exactly; the second group's last
  # row starts page 3, and the fifth group's last row starts page 4, which
  # the sixth group then fills; in between are two groups of one row.
  d <- subject_groups(c(7, 8, 1, 1, 5, 6, 2))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  rows_per_page <- expect_topic_lines(pages, d, "Subject", continued = "(continued)")
  expect_identical(rows_per_page, c(7L, 7L, 7L, 7L, 2L))
  # What that means on the pages, spelled out once: page 2 starts a group,
  # so nothing is repeated on it; page 3 starts with a repeat.
  expect_identical(first_row_line(pages[[2]]), c("S02", "t1", "r008"))
  expect_identical(first_row_line(pages[[3]]), c("S02", "(continued)", "t8", "r015"))
  expect_identical(first_row_line(pages[[4]]), c("S05", "(continued)", "t5", "r022"))
  expect_identical(first_row_line(pages[[5]]), c("S07", "t1", "r029"))
})

test_that("a table whose every group is one row repeats nothing", {
  skip_typst_compile_tests()
  d <- subject_groups(rep(1, 16))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "(continued)"), c(7L, 7L, 2L))
  expect_false(any(unlist(lapply(pages, function(page) page$text)) == "(continued)"))
})

test_that("a repeated value has no mark when the table has none", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  attr(d, "tabtibble_topic_continued") <- ""
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = ""), c(7L, 7L, 6L))
})

test_that("missing and empty topic values are groups, and their repeat is as empty as they are", {
  skip_typst_compile_tests()
  d <- subject_groups(c(9, 9, 9))
  d$Subject <- rep(c("S01", "", NA), each = 9)
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "(continued)"), c(7L, 7L, 7L, 6L))
  # Page 2 starts in the group of S01. Page 3 starts in the empty group and
  # page 4 in the missing one: a mark stands on the last line of its value,
  # and these values have no line.
  expect_identical(first_row_line(pages[[2]]), c("S01", "(continued)", "t8", "r008"))
  expect_identical(first_row_line(pages[[3]]), c("t6", "r015"))
  expect_identical(first_row_line(pages[[4]]), c("t4", "r022"))
  # A column with no word in it at all.
  d$Subject <- rep(c(NA, ""), times = c(14, 13))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "(continued)"), c(7L, 7L, 7L, 6L))
  expect_false("(continued)" %in% word_places(pages)$text)
})

test_that("three nested topic columns each repeat on a new page, and restart under a new outer value", {
  skip_typst_compile_tests()
  d <- data.frame(
    Part = rep(c("P1", "P2"), times = c(17, 12)),
    Treatment = rep(c("10mg", "20mg", "10mg"), times = c(9, 8, 12)),
    Subject = rep(c("S01", "S02", "S01", "S01", "S02"), times = c(5, 4, 8, 6, 6)),
    time = sprintf("t%d", sequence(c(5, 4, 8, 6, 6))),
    id = sprintf("r%03d", 1:29)
  )
  pages <- compile_typst_table(d, c("Part", "Treatment", "Subject"), page = seven_row_page)
  rows_per_page <- expect_topic_lines(pages, d, c("Part", "Treatment", "Subject"), continued = "(continued)")
  expect_identical(rows_per_page, c(7L, 7L, 7L, 7L, 1L))
  # Page 2: all three continue. Page 3: the part and treatment continue.
  # The subject S01 of P2 starts a group although the value is the same as
  # in the rows above it, because its part is new.
  expect_identical(
    first_row_line(pages[[2]]),
    c("P1", "(continued)", "10mg", "(continued)", "S02", "(continued)", "t3", "r008")
  )
  expect_identical(
    first_row_line(pages[[3]]),
    c("P1", "(continued)", "20mg", "(continued)", "S01", "(continued)", "t6", "r015")
  )
  expect_identical(row_line(pages[[3]], "r018"), c("P2", "10mg", "S01", "t1", "r018"))
})

test_that("a topic value repeats at the top of each column of a two-column page", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10, 10))
  pages <- compile_typst_table(d, "Subject", page = "#set page(width: 20cm, height: 6.4cm, margin: 0.8cm, columns: 2)")
  # A word is in the right column when it starts right of the page's middle
  # (10cm is 283.5pt).
  rows_per_column <- expect_topic_lines(pages, d, "Subject", continued = "(continued)", column_breaks = 283.5)
  expect_identical(rows_per_column, c(7L, 7L, 7L, 7L, 2L))
  # The second column of page 1 starts with a repeat on the same page.
  page <- pages[[1]]
  repeat_word <- page[page$text == "(continued)", ]
  expect_identical(nrow(repeat_word), 1L)
  expect_gt(repeat_word$x, 283.5)
  expect_identical(repeat_word$y, min(page$y[page$text %in% d$id]))
})

test_that("a wrapped topic value taller than its group's rows is right, without a warning, at every page size", {
  skip_typst_compile_tests()
  # A value of four or five lines in groups of three one-line rows.
  d <- data.frame(T1 = rep(long_value(1:8), each = 3), x = sprintf("x%d", 1:24), id = sprintf("r%03d", 1:24))
  attr(d, "tabtibble_widths") <- c(x = "1.2cm", id = "1.2cm")
  attr(d, "tabtibble_topic_continued") <- ""
  sizes <- rbind(
    # A size at which the first version of this layout did not converge
    # (a compiler warning, and a value printed twice on a page).
    data.frame(width = 7, height = 5.2),
    expand.grid(width = c(7, 8.5), height = seq(4.4, 8, by = 0.6))
  )
  page_counts <- integer(nrow(sizes))
  for (idx in seq_len(nrow(sizes))) {
    page <- sprintf("#set page(width: %scm, height: %scm, margin: 0.8cm)", sizes$width[[idx]], sizes$height[[idx]])
    pages <- compile_typst_table(d, "T1", page = page)
    # Text may reach the bottom margin, 0.8cm (22.7pt) above the page's end.
    expect_topic_column_words(pages, d, "T1", continued = "", bottom = sizes$height[[idx]] / 2.54 * 72 - 22.6)
    page_counts[[idx]] <- length(pages)
  }
  # From one row on a page to several groups on a page.
  expect_identical(range(page_counts), c(5L, 24L))
})

test_that("what a topic cell shows does not change the layout", {
  skip_typst_compile_tests()
  d <- data.frame(T1 = rep(long_value(1:8), each = 3), x = sprintf("x%d", 1:24), id = sprintf("r%03d", 1:24))
  attr(d, "tabtibble_widths") <- c(x = "1.2cm", id = "1.2cm")
  src <- typst_table_document(d, "T1", page = "#set page(width: 7cm, height: 6.2cm, margin: 0.8cm)")
  # Where every row is: with the repeat decided by the layout, with it shown
  # in every cell, and with it shown in none.
  decided <- row_places(src, d$id)
  expect_identical(decided$id, d$id)
  expect_gt(max(decided$page), 3)
  expect_identical(row_places(tell_repeats(src, TRUE), d$id), decided)
  expect_identical(row_places(tell_repeats(src, FALSE), d$id), decided)
  # The same for a table with room for its marks, whose repeats show them.
  d <- subject_groups(c(10, 10))
  src <- typst_table_document(d, "Subject", page = seven_row_page)
  decided <- row_places(src, d$id)
  expect_identical(decided$page, rep(1:3, times = c(7, 7, 6)))
  expect_identical(row_places(tell_repeats(src, TRUE), d$id), decided)
  expect_identical(row_places(tell_repeats(src, FALSE), d$id), decided)
})

# The first line a refused table's compile prints, with every measured
# length written as "<n>pt": the whole message, to compare with one written
# out in full.
refusal_message <- function(compiled) {
  expect_false(compiled$status == 0L)
  expect_null(compiled$pages)
  # Refused by tabtibble's own check, and nothing else said.
  expect_false(any(grepl("warning", compiled$output, fixed = TRUE)))
  gsub("-?[0-9]+([.][0-9]+)?pt", "<n>pt", compiled$output[[1]])
}

# What each refusal goes on to say can be done.
refusal_ways <- paste(
  "give the table more width, or put topic columns in the heading line",
  "(the table's tabtibble_topic_layout attribute)."
)

test_that("a topic value too tall for a page is refused with what to do", {
  skip_typst_compile_tests()
  d <- data.frame(Treatment = rep(long_value(1), 3), note = "n", id = sprintf("r%03d", 1:3))
  # The fixed columns leave the topic column the width of its longest word,
  # so its value takes five lines.
  attr(d, "tabtibble_widths") <- c(note = "1.8cm", id = "1.4cm")
  attr(d, "tabtibble_topic_continued") <- ""
  low_page <- "#set page(width: 7cm, height: 4cm, margin: 0.8cm)"
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Treatment", page = low_page))),
    paste(
      "error: assertion failed: tabtibble: a value of the topic column \"Treatment\" is too tall for the page.",
      "A topic value is kept in one piece: this one needs <n>pt and the page has <n>pt for it.",
      "Shorten it,", refusal_ways
    )
  )
  # A table with a caption is named by it.
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Treatment", page = low_page, caption = "Listing of \"things\""))),
    paste(
      "error: assertion failed: tabtibble: in the table \"Listing of \"things\"\", a value of the topic column",
      "\"Treatment\" is too tall for the page.",
      "A topic value is kept in one piece: this one needs <n>pt and the page has <n>pt for it.",
      "Shorten it,", refusal_ways
    )
  )
  # A page with room for the five lines under the header takes it.
  pages <- compile_typst_table(d, "Treatment", page = "#set page(width: 7cm, height: 5cm, margin: 0.8cm)")
  expect_topic_column_words(pages, d, "Treatment", continued = "", bottom = 5 / 2.54 * 72 - 22.68)
  # And so does the header layout on the low page.
  attr(d, "tabtibble_topic_layout") <- "header"
  expect_silent_typst_compile(compile_typst(typst_table_document(d, "Treatment", page = low_page)))
})

test_that("a repeated value whose mark would add a line is shown without it, in a table laid out as without a mark", {
  skip_typst_compile_tests()
  # Four lines fit under the header of this page and a value takes all
  # four: the mark would be a fifth.
  d <- data.frame(T1 = rep(long_value(1:2), each = 3), x = sprintf("x%d", 1:6), id = sprintf("r%03d", 1:6))
  attr(d, "tabtibble_widths") <- c(x = "1.2cm", id = "1.2cm")
  page <- "#set page(width: 7cm, height: 4.2cm, margin: 0.8cm)"
  pages <- compile_typst_table(d, "T1", page = page)
  # A page holds one row, so four of the six rows show a repeat.
  expect_identical(
    expect_topic_column_words(pages, d, "T1", continued = "", bottom = 4.2 / 2.54 * 72 - 22.68),
    rep(1L, 6)
  )
  with_mark <- word_places(pages)
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(word_places(compile_typst_table(d, "T1", page = page)), with_mark)
})

test_that("a topic column narrower than a word of its values is refused with what to do", {
  skip_typst_compile_tests()
  d <- data.frame(
    Treatment = rep("Pharmacokinetically equivalent", 3),
    note = "a note long enough to take all the width that its table can give it",
    id = sprintf("r%03d", 1:3)
  )
  attr(d, "tabtibble_topic_continued") <- ""
  narrow_page <- "#set page(width: 7cm, height: 12cm, margin: 0.8cm)"
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Treatment", page = narrow_page))),
    paste(
      "error: assertion failed: tabtibble: the topic column \"Treatment\" is narrower than the longest word of its",
      "values, which needs <n>pt of <n>pt. Shorten it,", refusal_ways
    )
  )
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Treatment", page = narrow_page, caption = "Listing 2"))),
    paste(
      "error: assertion failed: tabtibble: in the table \"Listing 2\", the topic column \"Treatment\" is narrower",
      "than the longest word of its values, which needs <n>pt of <n>pt. Shorten it,", refusal_ways
    )
  )
  # With room for the word, the value wraps between its words and is right.
  pages <- compile_typst_table(d, "Treatment", page = "#set page(width: 10cm, height: 12cm, margin: 0.8cm)")
  expect_topic_column_words(pages, d, "Treatment", continued = "")
})

test_that("a topic column left no width at all is refused without a negative width", {
  skip_typst_compile_tests()
  d <- data.frame(Subject = rep("S1", 3), note = "n", id = sprintf("r%03d", 1:3))
  # The two fixed columns are as wide as the page's 5.4cm of text.
  attr(d, "tabtibble_widths") <- c(note = "4cm", id = "1.4cm")
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Subject", page = "#set page(width: 7cm, height: 12cm, margin: 0.8cm)"))),
    paste(
      "error: assertion failed: tabtibble: the topic column \"Subject\" is narrower than the longest word of its",
      "values, which needs <n>pt where the other columns already take the table's whole width. Shorten it,", refusal_ways
    )
  )
})

test_that("a topic column wide enough for its values and not for the mark repeats them without it", {
  skip_typst_compile_tests()
  d <- data.frame(Subject = rep("S1", 20), note = "n", id = sprintf("r%03d", 1:20))
  # The fixed columns leave the topic column 21pt: "S1" fits it and so does
  # "S1 +", and "S1 (continued)" does not.
  attr(d, "tabtibble_widths") <- c(note = "2.9cm", id = "1.4cm")
  page <- "#set page(width: 7cm, height: 6.4cm, margin: 0.8cm)"
  pages <- compile_typst_table(d, "Subject", page = page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = ""), c(7L, 7L, 6L))
  expect_identical(first_row_line(pages[[2]]), c("S1", "n", "r008"))
  # Every word is where it is in the table without a mark.
  with_mark <- word_places(pages)
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(word_places(compile_typst_table(d, "Subject", page = page)), with_mark)
  # A mark that fits beside its value is shown, and moves nothing.
  attr(d, "tabtibble_topic_continued") <- "+"
  pages <- compile_typst_table(d, "Subject", page = page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "+"), c(7L, 7L, 6L))
  expect_identical(first_row_line(pages[[2]]), c("S1", "+", "n", "r008"))
  expect_identical(word_places(pages, drop = "+"), with_mark)
})

test_that("in one column a mark is shown beside the values it fits and left out beside those it does not", {
  skip_typst_compile_tests()
  # The table shares its width out ("1fr"), so it does not ask for room for
  # the marks: the topic column is as wide as its longest value, which has
  # no room for a mark, and the short value has.
  d <- data.frame(
    Group = rep(c("A", "Placebo for the run in"), each = 10),
    time = sprintf("t%d", rep(1:10, 2)),
    id = sprintf("r%03d", 1:20)
  )
  attr(d, "tabtibble_widths") <- c(time = "1fr", id = "2cm")
  pages <- compile_typst_table(d, "Group", page = seven_row_page)
  expect_identical(
    lapply(pages, first_row_line),
    list(
      c("A", "t1", "r001"),
      c("A", "(continued)", "t8", "r008"),
      c("Placebo", "for", "the", "run", "in", "t5", "r015")
    )
  )
  for (page in pages) {
    expect_no_overlap(page)
  }
  with_mark <- word_places(pages, drop = "(continued)")
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(word_places(compile_typst_table(d, "Group", page = seven_row_page)), with_mark)
})

# A listing of 300 rows as a study report has them: three parts of ten
# subjects of ten rows, with `n_data` numeric columns.
pk_listing <- function(n_data) {
  d <- data.frame(
    Part = rep(c("Part A", "Part B", "Part C"), each = 100),
    Subject = sprintf("S%03d", rep(1:30, each = 10))
  )
  data_cols <- c("Cmax", "Tmax", "AUClast", "AUCinf", "t1/2", "CL/F", "Vz/F", "MRT")
  for (j in seq_len(n_data)) {
    d[[data_cols[[j]]]] <- round(seq_len(300) * 1.2345 * j, 2)
  }
  d
}

# A4 portrait with 2cm margins.
a4_page <- "#set page(paper: \"a4\", margin: 2cm)"

test_that("a listing too wide for its marks is laid out exactly as without a mark", {
  skip_typst_compile_tests()
  # Eight data columns fill the page's width at 10pt. With room kept for
  # the marks, the topic columns would be narrowed, their marked values
  # would wrap, and the listing would take 13 pages for its 8.
  d <- pk_listing(8)
  pages <- compile_typst_table(d, c("Part", "Subject"), page = a4_page, size = "10pt")
  expect_identical(length(pages), 8L)
  with_mark <- word_places(pages)
  expect_false("(continued)" %in% with_mark$text)
  # The rows are one line each: a subject's ten rows take 165pt or 166pt
  # (places in a PDF are whole points).
  subject_rows <- sort(pages[[1]]$y[pages[[1]]$text %in% d$Subject])
  expect_identical(sort(unique(diff(subject_rows))), c(165L, 166L))
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(word_places(compile_typst_table(d, c("Part", "Subject"), page = a4_page, size = "10pt")), with_mark)
})

test_that("a listing with room for its marks shows one on every repeat, with its rows where they are without a mark", {
  skip_typst_compile_tests()
  d <- pk_listing(5)
  pages <- compile_typst_table(d, c("Part", "Subject"), page = a4_page, size = "10pt")
  expect_identical(length(pages), 8L)
  # The first row of each page: the number of rows on a page is the number
  # of its lines under the column header.
  rows_per_page <- vapply(pages, function(page) length(unique(page$y)) - 1L, integer(1))
  expect_identical(sum(rows_per_page), 300L)
  first_rows <- cumsum(c(1L, rows_per_page[-8]))
  for (p in 2:8) {
    i <- first_rows[[p]]
    expect_identical(
      first_row_line(pages[[p]]),
      c(
        strsplit(d$Part[[i]], " ", fixed = TRUE)[[1]], if (i %% 100 != 1) "(continued)",
        d$Subject[[i]], if (i %% 10 != 1) "(continued)",
        unname(vapply(names(d)[-(1:2)], function(col) topic_text(d, col, i), character(1)))
      )
    )
  }
  # Each of the seven later pages repeats its part, and six of them a
  # subject.
  with_mark <- word_places(pages)
  expect_identical(sum(with_mark$text == "(continued)"), 13L)
  attr(d, "tabtibble_topic_continued") <- ""
  without <- word_places(compile_typst_table(d, c("Part", "Subject"), page = a4_page, size = "10pt"))
  heights <- c("page", "text", "y")
  expect_identical(word_places(pages, drop = "(continued)")[heights], without[heights])
  # The room for the marks is in the topic columns: the data columns start
  # further right.
  expect_gt(with_mark$x[match("Cmax", with_mark$text)], without$x[match("Cmax", without$text)])
})

# Texts that Typst markup would not show as they are written. Every
# construct of the markup table of the Typst 0.15 syntax reference, and
# every shorthand of its symbols reference, is here at least once, alone and
# inside a text, with the characters around them that look like markup and
# are not.
markup_triggers <- c(
  # comments, and the term list that a leading slash starts
  "a // b", "// c", "/* c */ d", "a /* c", "/ z", "/ Term: desc", "/", "ng/mL", "term: desc",
  # the line-start markers: heading, bullet list, numbered list
  "= y", "== y", "=", "a = b", "x=1", "=1", "- w", "- 3", "-", "a - b", "+ x", "+", "a + b", "+1",
  "1. x", "12. x", "1.", "a. b", "A. x", "i. x", "1) x", "(1) x",
  # shorthands: dashes, soft hyphen, minus sign, ellipsis, no-break space
  "a--b", "a---b", "x-?y", "-1.5", "a -1", "1-2", "1e-05", "2024-01-05", "a...b", "wait...", "..", ".", "a.",
  "a~b", "~", "~=",
  # smart quotes
  "it's", "'q'", "'", "say \"hi\"", "\"",
  # strong, emphasis, raw, math
  "*b*", "*", "a*b", "_e_", "_", "a_b", "`raw`", "`", "a`b", "$x$", "$", "5$",
  # labels, references, code, escapes, content blocks
  "<lab>", "a <b> c", "<", ">", "<=", ">=", "<-", "->", "=>", "!=", "@ref", "@", "a@b.c", "#let", "#", "#1",
  "a\\b", "\\", "a\\\\b", "\\u{41}", "a [b] c", "[", "]",
  # links
  "https://example.com/x", "http://a.b", "see https://x.y.",
  # punctuation that is not markup, and text outside ASCII
  "100%", "a & b", "a:b", "(c)", "x^2", "a|b", "{x}", "a;b", "!", "\u00b5g/mL", "na\u00efve caf\u00e9", "\u03b1\u2013\u03b2",
  # line ends, which markup shows as one space, as it does a run of spaces:
  # a blank line among them would otherwise end a paragraph, and with it
  # the strong text of a column header or of a heading line
  "a\nb", "a\n\nb", "a\n \nb", "a \r\n\r\n b"
)

# What each text is shown as: its words, one space apart.
markup_shown <- squish(markup_triggers)

test_that("the markup triggers are distinct texts, shown as given but for their line ends", {
  expect_identical(anyDuplicated(markup_triggers), 0L)
  expect_identical(markup_shown[markup_shown != markup_triggers], rep("a b", 4))
})

test_that("a data cell shows every text as the characters given", {
  skip_typst_compile_tests()
  d <- data.frame(id = sprintf("r%03d", seq_along(markup_triggers)), value = markup_triggers)
  page <- compile_typst_table(d, page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  shown <- vapply(d$id, function(id) line_text(page, page$y[page$text == id], drop = id), character(1))
  expect_identical(unname(shown), markup_shown)
})

test_that("a number shows a minus sign, and a text or a date the hyphen-minus it has", {
  skip_typst_compile_tests()
  d <- data.frame(
    id = c("r001", "r002", "r003", "r004"),
    whole = c(-3L, 4L, NA, -20L),
    real = c(-1.5, 1e-10, -1e-10, NA),
    text = c("-1.5", "x -2", "1e-10", NA),
    date = as.Date(c("2024-01-05", "1999-12-31", NA, "2000-02-29"))
  )
  page <- compile_typst_table(d, page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  shown <- vapply(d$id, function(id) line_text(page, page$y[page$text == id], drop = id), character(1))
  # U+2212 for the sign of a number and of its exponent, in the integer and
  # the double column; the same characters in a text are a hyphen-minus, as
  # are those of a date. A missing value is an empty cell.
  expect_identical(
    unname(shown),
    c(
      "\u22123 \u22121.5 -1.5 2024-01-05",
      "4 1e\u221210 x -2 1999-12-31",
      "\u22121e\u221210 1e-10",
      "\u221220 2000-02-29"
    )
  )
})

test_that("a numeric topic column shows a minus sign, in its column and in the heading line", {
  skip_typst_compile_tests()
  d <- data.frame(Change = rep(c(-2.5, 1e-10), each = 2), time = c("t1", "t2", "t1", "t2"), id = sprintf("r%03d", 1:4))
  page <- compile_typst_table(d, "Change", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  expect_identical(row_line(page, "r001"), c("\u22122.5", "t1", "r001"))
  expect_identical(row_line(page, "r003"), c("1e\u221210", "t1", "r003"))
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_labels") <- TRUE
  page <- compile_typst_table(d, "Change", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  expect_identical(heading_lines(page, d$id), c("Change: \u22122.5", "Change: 1e\u221210"))
  # A topic column of text that reads as a number keeps its hyphen-minus.
  d$Change <- rep(c("-2.5", "1e-10"), each = 2)
  page <- compile_typst_table(d, "Change", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  expect_identical(heading_lines(page, d$id), c("Change: -2.5", "Change: 1e-10"))
})

test_that("a topic value in its column shows every text as the characters given", {
  skip_typst_compile_tests()
  d <- data.frame(topic = markup_triggers, id = sprintf("r%03d", seq_along(markup_triggers)))
  attr(d, "tabtibble_topic_continued") <- ""
  page <- compile_typst_table(d, "topic", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  shown <- vapply(d$id, function(id) line_text(page, page$y[page$text == id], drop = id), character(1))
  expect_identical(unname(shown), markup_shown)
})

test_that("a topic value in the heading line shows every text as the characters given", {
  skip_typst_compile_tests()
  d <- data.frame(topic = markup_triggers, id = sprintf("r%03d", seq_along(markup_triggers)))
  attr(d, "tabtibble_topic_layout") <- "header"
  page <- compile_typst_table(d, "topic", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  # Under the column header, a heading line and then its row, for each row.
  heights <- sort(unique(page$y))
  expect_identical(length(heights), 1L + 2L * nrow(d))
  expect_identical(vapply(heights[2 * seq_len(nrow(d)) + 1], function(y) line_text(page, y), character(1)), d$id)
  shown <- vapply(heights[2 * seq_len(nrow(d))], function(y) line_text(page, y), character(1))
  expect_identical(shown, markup_shown)
})

test_that("a column header shows every text as the characters given", {
  skip_typst_compile_tests()
  ids <- sprintf("c%03d", seq_along(markup_triggers))
  d <- as.data.frame(as.list(stats::setNames(ids, markup_triggers)), check.names = FALSE)
  page <- compile_typst_table(d, page = "#set page(width: 1200cm, height: auto, margin: 0.8cm)")[[1]]
  # A column starts where its cell does: the cells are left-aligned.
  row <- page[page$text %in% ids, ]
  expect_identical(row$text[order(row$x)], ids)
  left <- sort(row$x)
  header <- page[page$y == min(page$y), ]
  column <- findInterval(header$x, left - 1)
  shown <- vapply(
    seq_along(ids),
    function(j) paste(header$text[column == j][order(header$x[column == j])], collapse = " "),
    character(1)
  )
  expect_identical(shown, markup_shown)
})

test_that("a repeated topic value, hidden and shown, takes every text as the characters given", {
  skip_typst_compile_tests()
  # A group of two rows for each text, each a document of one page. The
  # second row's cell holds the text hidden, and shows it over the hidden
  # copy when it starts a page.
  ids <- sprintf("r%03d", seq_along(markup_triggers))
  tables <- lapply(seq_along(markup_triggers), function(k) {
    d <- data.frame(topic = rep(markup_triggers[[k]], 2), id = c(sprintf("q%03d", k), ids[[k]]))
    attr(d, "tabtibble_topic_continued") <- ""
    src <- typst_table_document(d, "topic", page = "#set page(width: 16cm, height: 10cm, margin: 0.8cm)")
    src
  })
  # As written: the hidden text compiles, and the second row shows its id
  # alone.
  hidden <- compile_typst(unlist(tables))
  expect_silent_typst_compile(hidden)
  expect_identical(length(hidden$pages), length(markup_triggers))
  second_rows <- vapply(
    seq_along(ids),
    function(k) line_text(hidden$pages[[k]], hidden$pages[[k]]$y[hidden$pages[[k]]$text == ids[[k]]], drop = ids[[k]]),
    character(1)
  )
  expect_identical(second_rows, rep("", length(ids)))
  # Made to show its repeat, as if it started a page: the text as given.
  shown <- compile_typst(unlist(lapply(tables, function(src) tell_repeats(src, TRUE))))
  expect_silent_typst_compile(shown)
  second_rows <- vapply(
    seq_along(ids),
    function(k) line_text(shown$pages[[k]], shown$pages[[k]]$y[shown$pages[[k]]$text == ids[[k]]], drop = ids[[k]]),
    character(1)
  )
  expect_identical(second_rows, markup_shown)
})

test_that("the continuation mark shows every text as the characters given", {
  skip_typst_compile_tests()
  # One table of two rows for each mark, each a document of one page; the
  # second row's cell is made to show its repeat, as if it started a page.
  ids <- sprintf("r%03d", seq_along(markup_triggers))
  tables <- lapply(seq_along(markup_triggers), function(k) {
    d <- data.frame(topic = c("value", "value"), id = c(sprintf("q%03d", k), ids[[k]]))
    attr(d, "tabtibble_topic_continued") <- markup_triggers[[k]]
    src <- typst_table_document(d, "topic", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")
    tell_repeats(src, TRUE)
  })
  # Compiled as one: each document's page setup starts a new page.
  compiled <- compile_typst(unlist(tables))
  expect_silent_typst_compile(compiled)
  expect_identical(length(compiled$pages), length(markup_triggers))
  shown <- vapply(
    seq_along(ids),
    function(k) {
      page <- compiled$pages[[k]]
      line_text(page, page$y[page$text == ids[[k]]], drop = c(ids[[k]], "value"))
    },
    character(1)
  )
  expect_identical(shown, markup_shown)
})

test_that("a heading line names a value of only a no-break space as blank", {
  skip_typst_compile_tests()
  d <- subject_groups(c(3, 3, 3))
  d$Subject <- rep(c("S01", " ", "S03"), each = 3)
  attr(d, "tabtibble_topic_layout") <- "header"
  pages <- compile_typst_table(d, "Subject", page = "#set page(width: 14cm, height: 12cm, margin: 0.8cm)")
  expect_topic_lines(pages, d, "Subject", continued = "(continued)", heading = 1L)
  expect_identical(heading_lines(pages[[1]], d$id), c("S01", "(blank)", "S03"))
})

test_that("a topic header line names a missing and an empty value, and compiles without a warning", {
  skip_typst_compile_tests()
  d <- data.frame(
    Part = rep(c("P1", NA), times = c(12, 6)),
    Subject = rep(c("S01", "", NA, "S01", NA), times = c(4, 4, 4, 3, 3)),
    time = sprintf("t%d", sequence(c(4, 4, 4, 3, 3))),
    id = sprintf("r%03d", 1:18)
  )
  attr(d, "tabtibble_topic_layout") <- "header"
  pages <- compile_typst_table(d, c("Part", "Subject"), page = seven_row_page)
  expect_topic_lines(pages, d, c("Part", "Subject"), continued = "(continued)", heading = 2L)
  lines <- unlist(lapply(pages, function(page) vapply(sort(unique(page$y)), function(y) line_text(page, y), character(1))))
  expect_identical(
    unique(sub(" (continued)", "", lines[!grepl("r[0-9]{3}$", lines) & lines != "time id"], fixed = TRUE)),
    c("P1, S01", "P1, (blank)", "P1, (missing)", "(missing), S01", "(missing), (missing)")
  )
  # With labels, a line says which value it is that the table lacks.
  attr(d, "tabtibble_topic_labels") <- TRUE
  pages <- compile_typst_table(d, c("Part", "Subject"), page = seven_row_page)
  expect_topic_lines(pages, d, c("Part", "Subject"), continued = "(continued)", heading = 2L, labels = TRUE)
})

# A table of one-line rows with three topic columns: two parts, each with
# two treatments, each with subjects of five or six rows.
part_treatment_subject <- function() {
  sizes <- c(5, 6, 5, 6, 5, 6, 5)
  data.frame(
    Part = rep(c("P1", "P2"), times = c(22, 16)),
    Treatment = rep(c("10mg", "20mg", "10mg", "20mg"), times = c(11, 11, 11, 5)),
    Subject = rep(sprintf("S%02d", c(1, 2, 1, 2, 1, 2, 1)), times = sizes),
    time = sprintf("t%d", sequence(sizes)),
    id = sprintf("r%03d", seq_len(sum(sizes)))
  )
}

test_that("one topic column in the heading line and two as columns repeat together on a new page", {
  skip_typst_compile_tests()
  d <- part_treatment_subject()
  attr(d, "tabtibble_topic_layout") <- c("header", "column", "column")
  attr(d, "tabtibble_topic_labels") <- TRUE
  pages <- compile_typst_table(d, c("Part", "Treatment", "Subject"), page = seven_row_page)
  rows_per_page <- expect_topic_lines(
    pages, d, c("Part", "Treatment", "Subject"), continued = "(continued)", heading = 1L, labels = TRUE
  )
  expect_gt(length(pages), 5)
  expect_gt(min(rows_per_page[-length(rows_per_page)]), 3L)
  # Page 2, spelled out: the heading line again, and on the first row under
  # it both columns' values, marked as repeated.
  lines <- vapply(sort(unique(pages[[2]]$y)), function(y) line_text(pages[[2]], y), character(1))
  expect_identical(
    lines[1:3],
    c("Treatment Subject time id", "Part: P1 (continued)", "10mg (continued) S02 (continued) t2 r007")
  )
  # Where part P2 starts, its line is new and the columns start again:
  # treatment 10mg and subject S01 are printed although the rows above
  # them, in P1, have a treatment and a subject too.
  page <- Filter(function(page) "r023" %in% page$text, pages)[[1]]
  lines <- vapply(sort(unique(page$y)), function(y) line_text(page, y), character(1))
  expect_identical(lines[which(lines == "Part: P2") + 1], "10mg S01 t1 r023")
})

test_that("two topic columns in the heading line and one as a column repeat together on a new page", {
  skip_typst_compile_tests()
  d <- part_treatment_subject()
  attr(d, "tabtibble_topic_layout") <- c(Part = "header", Treatment = "header", Subject = "column")
  pages <- compile_typst_table(d, c("Part", "Treatment", "Subject"), page = seven_row_page)
  rows_per_page <- expect_topic_lines(pages, d, c("Part", "Treatment", "Subject"), continued = "(continued)", heading = 2L)
  expect_gt(length(pages), 5)
  expect_gt(min(rows_per_page[-length(rows_per_page)]), 3L)
  lines <- vapply(sort(unique(pages[[2]]$y)), function(y) line_text(pages[[2]], y), character(1))
  expect_identical(lines[1:3], c("Subject time id", "P1, 10mg (continued)", "S02 (continued) t2 r007"))
})

test_that("every topic column in the heading line repeats the line on a new page", {
  skip_typst_compile_tests()
  d <- part_treatment_subject()
  attr(d, "tabtibble_topic_layout") <- "header"
  attr(d, "tabtibble_topic_labels") <- TRUE
  pages <- compile_typst_table(d, c("Part", "Treatment", "Subject"), page = seven_row_page)
  rows_per_page <- expect_topic_lines(
    pages, d, c("Part", "Treatment", "Subject"), continued = "(continued)", heading = 3L, labels = TRUE
  )
  expect_gt(length(pages), 5)
  expect_gt(min(rows_per_page[-length(rows_per_page)]), 3L)
})

test_that("a heading line has no mark where its group starts and the mark once on each page it is repeated on", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  attr(d, "tabtibble_topic_layout") <- "header"
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_topic_lines(pages, d, "Subject", continued = "(continued)", heading = 1L)
  expect_identical(
    lapply(pages, heading_lines, ids = d$id),
    list("S01", c("S01 (continued)", "S02"), "S02 (continued)", "S02 (continued)")
  )
  # Another mark, and none.
  attr(d, "tabtibble_topic_continued") <- "(more to come)"
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_topic_lines(pages, d, "Subject", continued = "(more to come)", heading = 1L)
  expect_identical(heading_lines(pages[[2]], d$id), c("S01 (more to come)", "S02"))
  attr(d, "tabtibble_topic_continued") <- ""
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_topic_lines(pages, d, "Subject", continued = "", heading = 1L)
  expect_identical(
    lapply(pages, heading_lines, ids = d$id),
    list("S01", c("S01", "S02"), "S02", "S02")
  )
})

test_that("a table with room for a long mark gives its topic column that room on every page, and no other", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  attr(d, "tabtibble_topic_continued") <- "(continued from the page before)"
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(
    expect_topic_lines(pages, d, "Subject", continued = "(continued from the page before)"),
    c(7L, 7L, 6L)
  )
  # The column after the topic column starts at the same place on a page
  # with a repeat as on the page without one.
  time_x <- vapply(pages, function(page) page$x[page$text == "time"], numeric(1))
  expect_identical(time_x, rep(time_x[[1]], 3))
  expect_identical(first_row_line(pages[[2]]), c("S01", "(continued", "from", "the", "page", "before)", "t8", "r008"))
  # It starts where the marked value ends, the two cells' insets (10pt)
  # further right; places in a PDF are whole points.
  mark_end <- pages[[2]][pages[[2]]$text == "before)", ]
  expect_lte(abs(time_x[[1]] - (mark_end$x + mark_end$width) - 10), 1)
  # The rows are where they are without a mark.
  with_mark <- word_places(pages, drop = c("(continued", "from", "the", "page", "before)"))
  attr(d, "tabtibble_topic_continued") <- ""
  without <- word_places(compile_typst_table(d, "Subject", page = seven_row_page))
  heights <- c("page", "text", "y")
  expect_identical(with_mark[heights], without[heights])
})

test_that("a table without room for a long mark repeats its values without it, laid out as without a mark", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  attr(d, "tabtibble_topic_continued") <- "(continued from the page before)"
  page <- "#set page(width: 6cm, height: 6.4cm, margin: 0.8cm)"
  pages <- compile_typst_table(d, "Subject", page = page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = ""), c(7L, 7L, 6L))
  expect_identical(first_row_line(pages[[2]]), c("S01", "t8", "r008"))
  attr(d, "tabtibble_topic_continued") <- ""
  expect_identical(word_places(compile_typst_table(d, "Subject", page = page)), word_places(pages))
})

# A table of twelve one-line rows with two topic columns: two parts of two
# subjects of three rows.
part_subject <- function() {
  data.frame(
    Part = rep(c("P1", "P2"), each = 6),
    Subject = rep(c("S01", "S02", "S01", "S02"), each = 3),
    time = sprintf("t%d", rep(1:3, 4)),
    id = sprintf("r%03d", 1:12)
  )
}

# The three forms of a table with two topic columns.
two_topic_layouts <- list("column", "header", c("header", "column"))

# The width of the Subject column in `word_places()`: from its header to
# the header of the column after it.
subject_column_width <- function(places) {
  places$x[match("time", places$text)] - places$x[match("Subject", places$text)]
}

test_that("a table of one page with room for its marks has every line at the same height as without a mark", {
  skip_typst_compile_tests()
  page <- "#set page(width: 14cm, height: 12cm, margin: 0.8cm)"
  heights <- c("page", "text", "y")
  for (layout in two_topic_layouts) {
    d <- part_subject()
    attr(d, "tabtibble_topic_layout") <- layout
    with_mark <- word_places(compile_typst_table(d, c("Part", "Subject"), page = page))
    attr(d, "tabtibble_topic_continued") <- ""
    without <- word_places(compile_typst_table(d, c("Part", "Subject"), page = page))
    expect_identical(max(with_mark$page), 1L)
    expect_identical(with_mark[heights], without[heights])
    # The room is there: a subject's column, from its header to the next
    # one, is wider by what "S01 (continued)" has over "Subject" in bold
    # (28pt; places in a PDF are whole points).
    if (!identical(layout, "header")) {
      expect_lte(abs(subject_column_width(with_mark) - subject_column_width(without) - 28), 1)
    }
  }
})

test_that("a table of one page without room for its marks has every word where it is without a mark", {
  skip_typst_compile_tests()
  # The note takes all the width the page has, in each of the three forms.
  page <- "#set page(width: 10cm, height: 24cm, margin: 0.8cm)"
  for (layout in two_topic_layouts) {
    d <- part_subject()
    d <- cbind(d[c("Part", "Subject", "time")], note = "a note long enough to take all the width its table can give it", d["id"])
    attr(d, "tabtibble_topic_layout") <- layout
    with_mark <- word_places(compile_typst_table(d, c("Part", "Subject"), page = page))
    attr(d, "tabtibble_topic_continued") <- ""
    expect_identical(with_mark, word_places(compile_typst_table(d, c("Part", "Subject"), page = page)))
    expect_identical(max(with_mark$page), 1L)
  }
})

# The setup of a page 12cm high whose text is hyphenated.
hyphenating_page <- function(width) {
  c(sprintf("#set page(width: %scm, height: 12cm, margin: 0.8cm)", width), "#set text(lang: \"en\", hyphenate: true)")
}

test_that("a topic value is not hyphenated, so a document that hyphenates is refused or laid out the same", {
  skip_typst_compile_tests()
  d <- data.frame(
    Treatment = rep("Pharmacokinetically equivalent", 3),
    note = "a note long enough to take all the width that its table can give it",
    id = sprintf("r%03d", 1:3)
  )
  attr(d, "tabtibble_topic_continued") <- ""
  # Hyphenated, the long word would fit its column; a topic cell keeps it
  # whole, and the table is refused as in a document that does not hyphenate.
  compiled <- compile_typst(typst_table_document(d, "Treatment", page = hyphenating_page(7)))
  expect_false(compiled$status == 0L)
  expect_match(compiled$output[[1]], "tabtibble: the topic column \"Treatment\" is narrower than the longest word of its values")
  # With room for the word the value breaks between its words only.
  pages <- compile_typst_table(d, "Treatment", page = hyphenating_page(10))
  expect_topic_column_words(pages, d, "Treatment", continued = "")
  expect_true(all(c("Pharmacokinetically", "equivalent") %in% pages[[1]]$text))
})

# Topic values of one to four lines in a column about 2.5cm wide, the
# shortest among the longest. Their last lines are of every length, so some
# have room for a mark and some have none.
wrapping_values <- function() {
  words <- c("lorem", "ipsum", "dolor", "sit", "amet", "consectetur", "adipiscing", "elit")
  n_words <- c(4, 0, 6, 1, 7, 2, 5, 3)
  vapply(1:8, function(k) paste(c(sprintf("G%d", k), words[seq_len(n_words[[k]])]), collapse = " "), character(1))
}

test_that("across page sizes a table is refused or laid out with the mark exactly as without it, its marks in their column", {
  skip_typst_compile_tests()
  # Wrapped topic values on pages that hold from one of them to a few.
  d <- data.frame(T1 = rep(wrapping_values(), each = 3), x = sprintf("x%d", 1:24), id = sprintf("r%03d", 1:24))
  attr(d, "tabtibble_widths") <- c(x = "1.2cm", id = "1.2cm")
  unmarked <- d
  attr(unmarked, "tabtibble_topic_continued") <- ""
  cases <- merge(data.frame(width = c(6.5, 7, 8)), data.frame(height = seq(3.4, 5, by = 0.4)))
  refused <- logical(nrow(cases))
  repeats <- integer(nrow(cases))
  marks <- integer(nrow(cases))
  for (idx in seq_len(nrow(cases))) {
    page <- sprintf("#set page(width: %scm, height: %scm, margin: 0.8cm)", cases$width[[idx]], cases$height[[idx]])
    compiled <- compile_typst(typst_table_document(d, "T1", page = page))
    without <- compile_typst(typst_table_document(unmarked, "T1", page = page))
    refused[[idx]] <- compiled$status != 0L
    if (refused[[idx]]) {
      # For a value, and so without the mark too, in the same words.
      expect_match(compiled$output[[1]], "^error: assertion failed: tabtibble: ")
      expect_false(any(grepl("warning", compiled$output, fixed = TRUE)))
      expect_identical(compiled$output[[1]], without$output[[1]])
    } else {
      expect_silent_typst_compile(compiled)
      expect_silent_typst_compile(without)
      # But for its marks, the table is the one without a mark, word for
      # word and place for place.
      expect_identical(word_places(compiled$pages, drop = "(continued)"), word_places(without$pages))
      # The margin is 0.8cm (22.68pt) above the page's end. A row ends with
      # its cell's bottom inset (5pt) under its text, so text within 3pt of
      # the margin belongs to a row that runs past it (a word's box in the
      # PDF reaches about 1pt below its line).
      bottom <- cases$height[[idx]] / 2.54 * 72 - 22.68
      for (words in compiled$pages) {
        expect_no_overlap(words)
        expect_lte(max(words$y + words$height), bottom - 3)
        mark <- words[words$text == "(continued)", ]
        # A mark ends in its own cell: the next column's text starts at its
        # header, the two cells' insets (10pt) further right.
        next_column <- words$x[words$text == "x" & words$y == min(words$y)]
        expect_true(all(mark$x + mark$width <= next_column - 9))
        # It stands on a line of its value, right of a word of it.
        beside <- vapply(seq_len(nrow(mark)), function(m) any(words$y == mark$y[[m]] & words$x < mark$x[[m]]), logical(1))
        expect_true(all(beside))
        marks[[idx]] <- marks[[idx]] + nrow(mark)
        # The page's first row shows a repeat unless it starts a group of
        # three.
        first_row <- min(match(words$text, d$id), na.rm = TRUE)
        repeats[[idx]] <- repeats[[idx]] + (first_row %% 3 != 1)
      }
    }
  }
  # Of the fifteen page sizes, four are too low for a value and are refused.
  # Of the repeats on the others, some have room for the mark and most have
  # none.
  expect_identical(sum(refused), 4L)
  expect_identical(sum(repeats), 91L)
  expect_identical(sum(marks), 18L)
})

test_that("tables that follow each other in a document each repeat their own values, on pages they share", {
  skip_typst_compile_tests()
  # Three tables, one after the other, each in a breakable figure: topic
  # column; heading line over a topic column; heading line, without a mark.
  # A table finds the rows that start a page among its own rows only.
  by_subject <- subject_groups(c(5, 4))
  by_subject$id <- sprintf("a%03d", 1:9)
  by_group <- data.frame(
    Part = rep(c("P1", "P2"), times = c(6, 3)),
    Group = rep(c("G1", "G2", "G1"), times = c(4, 2, 3)),
    dose = sprintf("d%d", sequence(c(4, 2, 3))),
    id = sprintf("b%03d", 1:9)
  )
  attr(by_group, "tabtibble_topic_layout") <- c("header", "column")
  attr(by_group, "tabtibble_topic_labels") <- TRUE
  by_arm <- data.frame(Arm = rep(c("X1", "X2"), times = c(8, 4)), visit = sprintf("v%d", sequence(c(8, 4))), id = sprintf("c%03d", 1:12))
  attr(by_arm, "tabtibble_topic_layout") <- "header"
  attr(by_arm, "tabtibble_topic_continued") <- ""
  compiled <- compile_typst(c(
    typst_table_document(by_subject, "Subject", page = seven_row_page),
    # Without the page setup, which would start a new page.
    typst_table_document(by_group, c("Part", "Group"))[-(1:3)],
    typst_table_document(by_arm, "Arm")[-(1:3)]
  ))
  expect_silent_typst_compile(compiled)
  pages <- compiled$pages
  # Each table has a word in its column header that the others have not.
  rows_by_subject <- expect_topic_lines(
    table_parts(pages, "Subject", c("Group", "visit")), by_subject, "Subject", continued = "(continued)"
  )
  rows_by_group <- expect_topic_lines(
    table_parts(pages, "Group", c("Subject", "visit")), by_group, c("Part", "Group"),
    continued = "(continued)", heading = 1L, labels = TRUE
  )
  rows_by_arm <- expect_topic_lines(table_parts(pages, "visit", c("Subject", "Group")), by_arm, "Arm", continued = "", heading = 1L)
  # Every table runs over a page break, and starts on the page the one
  # before it ends on.
  expect_identical(rows_by_subject, c(7L, 2L))
  expect_identical(sum(rows_by_group), 9L)
  expect_gt(length(rows_by_group), 1L)
  expect_identical(sum(rows_by_arm), 12L)
  expect_gt(length(rows_by_arm), 1L)
  expect_true(any(pages_with(pages, by_subject) & pages_with(pages, by_group)))
  expect_true(any(pages_with(pages, by_group) & pages_with(pages, by_arm)))
  # The marked tables have repeats to mark, the second one in its heading
  # line and in its column.
  expect_identical(sum(word_places(table_parts(pages, "Subject", c("Group", "visit")))$text == "(continued)"), 1L)
  expect_gte(sum(word_places(table_parts(pages, "Group", c("Subject", "visit")))$text == "(continued)"), 2L)
  expect_identical(sum(word_places(table_parts(pages, "visit", c("Subject", "Group")))$text == "(continued)"), 0L)
})

test_that("a table over pages repeats its own values under a table in the page header", {
  skip_typst_compile_tests()
  # The table in the page header is written again on every page, so in the
  # order of the document its rows lie among the rows of the table under it.
  site <- data.frame(Site = c("H1", "H2", "H3"), hx = c("u", "v", "w"), id = sprintf("h%d", 1:3))
  d <- data.frame(
    Group = sprintf("G%d", (0:39) %/% 12 + 1), Subject = sprintf("S%02d", (0:39) %/% 4 + 1),
    x = sprintf("x%d", 1:40), id = sprintf("r%03d", 1:40)
  )
  page <- c("#set page(width: 10cm, height: 9cm, margin: (top: 3.6cm, rest: 0.8cm), header: [", typst_table_source(site, "Site"), "])")
  pages <- compile_typst_table(d, c("Group", "Subject"), page = page)
  # Seven rows to a page: the first row of each page has the repeats, with
  # their marks, and no other row has one.
  expect_identical(
    expect_topic_lines(table_parts(pages, "Subject", character(0)), d, c("Group", "Subject"), continued = "(continued)"),
    c(7L, 7L, 7L, 7L, 7L, 5L)
  )
  expect_identical(row_line(pages[[3]], "r015"), c("G2", "(continued)", "S04", "(continued)", "x15", "r015"))
  # The table of the header is whole on every page, each of its groups one
  # row.
  for (p in seq_along(pages)) {
    expect_identical(expect_topic_lines(table_parts(pages[p], "Site", "Subject"), site, "Site", continued = "(continued)"), 3L)
  }
})

test_that("a heading line is marked as a repeat of its own table's line, with heading-line tables in the page header and footer", {
  skip_typst_compile_tests()
  # The tables of the page header and footer are written again on every
  # page, so their heading lines lie among the body table's in the order of
  # the document. The body's line repeated at the top of a page has the mark
  # exactly where its group began on an earlier page; theirs never have it.
  top <- data.frame(Site = "Top", hx = c("u", "v"), id = c("h1", "h2"))
  bottom <- data.frame(Site = "Bottom", fx = c("u", "v"), id = c("f1", "f2"))
  d <- data.frame(Group = rep(c("B1", "B2", "B3"), each = 14), x = sprintf("x%d", 1:42), id = sprintf("r%03d", 1:42))
  for (tbl in c("top", "bottom", "d")) {
    one <- get(tbl)
    attr(one, "tabtibble_topic_layout") <- "header"
    assign(tbl, one)
  }
  page <- c(
    "#set page(width: 10cm, height: 10cm, margin: (x: 0.8cm, y: 2.6cm), header: [",
    typst_table_source(top, "Site"), "], footer: [", typst_table_source(bottom, "Site"), "])"
  )
  pages <- compile_typst_table(d, "Group", page = page)
  expect_gt(length(pages), 3L)
  first_of_group <- d$id[!duplicated(d$Group)]
  for (p in seq_along(pages)) {
    lines <- vapply(sort(unique(pages[[p]]$y)), function(y) line_text(pages[[p]], y), character(1))
    expect_identical(lines[grepl("^(Top|Bottom)", lines)], c("Top", "Bottom"))
    rows <- pages[[p]][pages[[p]]$text %in% d$id, ]
    top_row <- rows$text[which.min(rows$y)]
    continuing <- !(top_row %in% first_of_group)
    expected <- c(
      if (continuing) paste(d$Group[d$id == top_row], "(continued)"),
      d$Group[d$id %in% intersect(rows$text, first_of_group)]
    )
    expect_identical(lines[grepl("^B[0-9]", lines)], expected)
  }
})

test_that("a table reads its own rows' markers, and nothing else that has their label", {
  skip_typst_compile_tests()
  # A raw column whose every cell holds metadata with the label of the
  # markers: without a value, and with the fields of a marker. Each shows
  # "x".
  d <- data.frame(
    Arm = rep(c("A", "B", "C", "D", "E"), each = 5)[1:24],
    mark = rep(c("#metadata(none)<tabtibble-topic-row>x", "#metadata((table: none, row: 1))<tabtibble-topic-row>x"), 12),
    id = sprintf("r%03d", 1:24)
  )
  attr(d, "tabtibble_typst_raw") <- "mark"
  shown <- d
  shown$mark <- "x"
  pages <- compile_typst_table(d, "Arm", page = "#set page(width: 10cm, height: 7cm, margin: 0.8cm)")
  expect_identical(expect_topic_lines(pages, shown, "Arm", continued = "(continued)"), c(8L, 8L, 8L))
  expect_identical(row_line(pages[[2]], "r009"), c("B", "(continued)", "x", "r009"))
  # The document's own metadata with that label, before, between and after
  # two tables; the tables are the two of a document without it. With the
  # document's four there is one such element for each row of each table.
  first <- data.frame(Arm = rep(c("A", "B"), each = 6), visit = sprintf("v%d", 1:12), id = sprintf("a%03d", 1:12))
  second <- data.frame(Dose = rep(c("D1", "D2"), each = 5), time = sprintf("t%d", 1:10), id = sprintf("b%03d", 1:10))
  setup <- c("#set page(width: 10cm, height: 6.4cm, margin: 0.8cm)", "#set text(size: 9pt)")
  count <- "#context [labelled #query(<tabtibble-topic-row>).len()]"
  with_metadata <- compile_typst(c(
    setup,
    "#metadata(none)<tabtibble-topic-row>",
    typst_table_source(first, "Arm"),
    "#metadata(1)<tabtibble-topic-row>",
    "#metadata((table: 1, row: 1))<tabtibble-topic-row>",
    typst_table_source(second, "Dose"),
    "#metadata((row: 2))<tabtibble-topic-row>",
    count
  ))
  expect_silent_typst_compile(with_metadata)
  without <- compile_typst(c(setup, typst_table_source(first, "Arm"), typst_table_source(second, "Dose"), count))
  expect_silent_typst_compile(without)
  expect_identical(word_places(with_metadata$pages, drop = "26"), word_places(without$pages, drop = "22"))
  expect_identical(sum(word_places(with_metadata$pages)$text == "26"), 1L)
  expect_identical(sum(word_places(without$pages)$text == "22"), 1L)
  expect_identical(expect_topic_lines(table_parts(without$pages, "Arm", "Dose"), first, "Arm", continued = "(continued)"), c(7L, 5L))
  expect_identical(
    expect_topic_lines(table_parts(without$pages, "Dose", c("Arm", "labelled")), second, "Dose", continued = "(continued)"),
    c(7L, 3L)
  )
})

test_that("a table with a table in one of its cells repeats its own values, by its own rows", {
  skip_typst_compile_tests()
  # The first row's cell holds a table of six rows, whose markers lie
  # between those of the first and the second row of the table around it,
  # with the numbers of its rows 2 to 6.
  inner <- data.frame(Lot = sprintf("L%d", 1:6), n = sprintf("n%d", 1:6))
  attr(inner, "tabtibble_topic_continued") <- "(more)"
  d <- data.frame(Arm = "A", detail = "none", id = sprintf("r%03d", 1:10))
  d$detail[[1]] <- paste(typst_table_source(inner, "Lot"), collapse = "\n")
  attr(d, "tabtibble_typst_raw") <- "detail"
  pages <- compile_typst_table(d, "Arm", page = "#set page(width: 10cm, height: 9cm, margin: 0.8cm)")
  # The table breaks after its fifth row, and only the sixth has a repeat.
  expect_identical(lapply(pages, function(page) page$text[page$text %in% d$id]), list(d$id[1:5], d$id[6:10]))
  expect_identical(row_line(pages[[2]], "r006"), c("A", "(continued)", "none", "r006"))
  expect_identical(sum(word_places(pages)$text == "(continued)"), 1L)
  expect_identical(sum(word_places(pages)$text == "(more)"), 0L)
  expect_identical(word_places(pages)$text[word_places(pages)$text %in% inner$Lot], inner$Lot)
})

test_that("a table printed twice in a document repeats its values in each place it is printed", {
  skip_typst_compile_tests()
  # The same content twice, the second time 2cm down a new page: its rows
  # break over the pages at other rows than those of the first.
  d <- data.frame(Arm = rep(c("A", "B"), times = c(5, 9)), visit = sprintf("v%d", 1:14), id = sprintf("r%03d", 1:14))
  compiled <- compile_typst(c(
    "#set page(width: 10cm, height: 6.4cm, margin: 0.8cm)", "#set text(size: 9pt)",
    "#let twice = [", typst_table_source(d, "Arm"), "]",
    "#twice", "#pagebreak()", "#v(2cm)", "#twice"
  ))
  expect_silent_typst_compile(compiled)
  expect_identical(expect_topic_lines(compiled$pages[1:2], d, "Arm", continued = "(continued)"), c(7L, 7L))
  expect_identical(expect_topic_lines(compiled$pages[3:5], d, "Arm", continued = "(continued)"), c(3L, 7L, 4L))
})

test_that("a table gives its marks room from one page width on, and compiles without a word on either side of it", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  # With room for its marks this table is 121.611pt wide. It asks for the
  # room when the page has at least 0.01pt more than that between its
  # margins of 20pt: the widths here go across that in steps of 0.005pt.
  spare <- seq(-0.0475, 0.0525, by = 0.005)
  asked <- logical(length(spare))
  heights <- c("page", "text", "y")
  for (k in seq_along(spare)) {
    page <- sprintf("#set page(width: %.4fpt, height: 6.4cm, margin: 20pt)", 121.611 + 40 + spare[[k]])
    pages <- compile_typst_table(d, "Subject", page = page)
    places <- word_places(pages, drop = "(continued)")
    # The subject's column is 43pt wide for its header and 71pt for its
    # marked values.
    asked[[k]] <- subject_column_width(places) > 57
    # With the room every repeat has its mark, and without it none has.
    expect_identical(
      expect_topic_lines(pages, d, "Subject", continued = if (asked[[k]]) "(continued)" else ""),
      c(7L, 7L, 6L)
    )
    # The rows are at the same heights at every width.
    if (k == 1) {
      first_places <- places
    }
    expect_identical(places[heights], first_places[heights])
  }
  expect_identical(asked, spare > 0.01)
})

# A document's rule for the text of the column header's row, by the row's
# number, as a document that sets its headers in another weight or size has
# it.
bold_header_row <- "#show table.cell.where(y: 0): set text(weight: \"bold\")"
small_header_row <- "#show table.cell.where(y: 0): set text(size: 5pt)"

test_that("a rule for the column header's row moves the width a table gives its marks room from as it moves the table's", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  # The column header's cell asks for the room, so the room is measured in
  # the header's weight and size, and the cells under it in their own.
  # * In bold the table with the room is 127.29pt wide, and the subject's
  #   column 40pt without the room and 72pt with it: every repeat has its
  #   mark.
  # * At 5pt it is 88.807pt wide and the column 27pt or 41pt: the room asked
  #   for is that of a mark at 5pt, a mark at the size of the rows' text does
  #   not fit it, and no repeat has one. The header is lower, and a page
  #   holds eight rows.
  documents <- rbind(
    data.frame(rule = bold_header_row, width = 127.29, column = 56, continued = "(continued)", rows = "7 7 6"),
    data.frame(rule = small_header_row, width = 88.807, column = 34, continued = "", rows = "8 8 4")
  )
  # Well short of the room, across the 0.01pt it is asked from, and well
  # past it.
  spare <- c(-3, seq(-0.045, 0.055, by = 0.01), 3)
  for (k in seq_len(nrow(documents))) {
    asked <- logical(length(spare))
    for (j in seq_along(spare)) {
      page <- c(
        sprintf("#set page(width: %.4fpt, height: 6.4cm, margin: 20pt)", documents$width[[k]] + 40 + spare[[j]]),
        documents$rule[[k]]
      )
      pages <- compile_typst_table(d, "Subject", page = page)
      asked[[j]] <- subject_column_width(word_places(pages)) > documents$column[[k]]
      rows <- expect_topic_lines(pages, d, "Subject", continued = if (asked[[j]]) documents$continued[[k]] else "")
      expect_identical(paste(rows, collapse = " "), documents$rows[[k]])
    }
    expect_identical(asked, spare > 0.01)
  }
})

test_that("a rule for a row under the column header, by the row's number, costs a table at most its marks or its width", {
  skip_typst_compile_tests()
  # A note of one letter in the first row and of four words in the others.
  d <- subject_groups(c(10, 10))
  d <- cbind(d[c("Subject", "time")], note = c("n", rep("lorem ipsum dolor sit", 19)), d["id"])
  unmarked <- d
  attr(unmarked, "tabtibble_topic_continued") <- ""
  # The cells of the rows under the column header are measured in the first
  # of those rows, so in what a document sets for that row. With the room
  # for its marks this table is 210.334pt wide, and 252.39pt where the notes
  # are at 13pt; the page has 231.362pt for it, between the two.
  page <- "#set page(width: 271.362pt, height: 6.4cm, margin: 20pt)"
  # * Larger text in the first row: the notes are measured larger than they
  #   are. The table has the room and does not ask for it: it is the table
  #   without a mark.
  first_row <- c(page, "#show table.cell.where(y: 1): set text(size: 13pt)")
  pages <- compile_typst_table(d, "Subject", page = first_row)
  expect_identical(word_places(pages), word_places(compile_typst_table(unmarked, "Subject", page = first_row)))
  # * Larger text in a row further down: its note is measured smaller than
  #   it is. The table asks for room it has not, and Typst narrows its
  #   columns as it does those of any table wider than its place: a note
  #   wraps that does not without the mark, and nothing is refused, lost or
  #   outside the table's place.
  fifth_row <- c(page, "#show table.cell.where(y: 5): set text(size: 13pt)")
  pages <- compile_typst_table(d, "Subject", page = fifth_row)
  expect_identical(unlist(lapply(pages, function(pg) pg$text[pg$text %in% d$id])), d$id)
  expect_lte(max(vapply(pages, function(pg) max(pg$x + pg$width), numeric(1))), 251.362)
  for (pg in pages) {
    expect_no_overlap(pg)
  }
  note <- c("lorem", "ipsum", "dolor", "sit")
  expect_identical(lines_with(compile_typst_table(unmarked, "Subject", page = fifth_row), note), 19L)
  expect_identical(lines_with(pages, note), 20L)
})

test_that("a table is measured from its cells where it can be, and to the width of the whole table measured", {
  skip_typst_compile_tests()
  # A topic column as wide as its marked values.
  expect_table_width(subject_groups(c(10, 10)), "Subject", "121.61pt", from = "cells")
  # A heading line with its mark that is wider than the columns under it,
  # over two topic columns.
  d <- part_treatment_subject()
  d$Part <- paste(d$Part, "of the study as it was planned")
  attr(d, "tabtibble_topic_layout") <- c("header", "column", "column")
  attr(d, "tabtibble_topic_labels") <- TRUE
  expect_table_width(d, c("Part", "Treatment", "Subject"), "213.95pt", from = "cells")
  # Every topic column in the heading line.
  attr(d, "tabtibble_topic_layout") <- "header"
  expect_table_width(d, c("Part", "Treatment", "Subject"), "340.17pt", from = "cells")
  # Columns of a fixed width, and a rule after a row-header column.
  d <- subject_groups(c(3, 3))
  attr(d, "tabtibble_widths") <- c(time = "3cm", id = "20pt")
  attr(d, "tabtibble_header_cols") <- 1
  expect_table_width(d, "Subject", "172.08pt", from = "cells")
  # A raw column whose cells set their own inset, which a stack of the
  # column's cells would not have: such a table is measured whole.
  d <- subject_groups(c(3, 3))
  d$time <- "#table.cell(inset: 20pt)[t]"
  attr(d, "tabtibble_typst_raw") <- "time"
  expect_table_width(d, "Subject", "135.79pt", from = "whole")
})

test_that("a table with topic columns says which of them are in the heading line and which are columns", {
  skip_typst_compile_tests()
  d <- part_treatment_subject()
  topics <- c("Part", "Treatment", "Subject")
  # Three tables in a document, in the three kinds of layout: each says
  # the layout it was asked for and the form it has, in the document's
  # order. What they say shows nowhere on their own pages.
  attr(d, "tabtibble_topic_layout") <- c("header", "column", "column")
  mixed <- typst_table_document(d, topics, page = seven_row_page)
  attr(d, "tabtibble_topic_layout") <- "header"
  in_line <- typst_table_document(d, topics)[-(1:3)]
  attr(d, "tabtibble_topic_layout") <- NULL
  columns <- typst_table_document(d, topics)[-(1:3)]
  compiled <- compile_typst_forms(c(mixed, in_line, columns))
  expect_identical(
    compiled$forms,
    rbind(
      data.frame(asked = "header+column+column", heading = "Part", columns = "Treatment+Subject"),
      data.frame(asked = "header+header+header", heading = "Part+Treatment+Subject", columns = ""),
      data.frame(asked = "column+column+column", heading = "", columns = "Part+Treatment+Subject")
    )
  )
  # The pages are those of the document without the question.
  expect_identical(word_places(compiled$pages), word_places(compile_typst(c(mixed, in_line, columns))$pages))
})

test_that("an \"auto\" table that would be refused as columns puts its topic column in the heading line", {
  skip_typst_compile_tests()
  # One topic column with a value of one long word, a column of text and
  # eight columns of one wide character, on a portrait A4 page with the
  # margins and the text size a Quarto document has: counted in characters
  # the table fits, and Typst narrows the topic column to less than its
  # word.
  d <- data.frame(
    Subject = rep("AAAAAAAAAAAAAAz0", 3),
    Parameter = c("Area under the concentration-time curve from time zero to infinity", "Cmax", "Tmax")
  )
  for (name in LETTERS[1:8]) {
    d[[name]] <- "W"
  }
  page <- "#set page(paper: \"a4\", margin: (x: 1.25in, y: 1.25in))"
  as_columns <- compile_typst(typst_table_document(d, "Subject", page = page, size = "11pt"))
  expect_false(as_columns$status == 0L)
  expect_match(as_columns$output[[1]], "tabtibble: the topic column \"Subject\" is narrower than the longest word of its values")
  attr(d, "tabtibble_topic_layout") <- "auto"
  auto <- compile_typst_forms(typst_table_document(d, "Subject", page = page, size = "11pt"))
  expect_identical(auto$forms, data.frame(asked = "auto", heading = "Subject", columns = ""))
  # It is the table that the "header" layout gives.
  attr(d, "tabtibble_topic_layout") <- "header"
  expect_identical(
    word_places(auto$pages),
    word_places(compile_typst_table(d, "Subject", page = page, size = "11pt"))
  )
  # With room for the word the same table keeps its topic column a column.
  attr(d, "tabtibble_topic_layout") <- "auto"
  roomy <- compile_typst_forms(typst_table_document(d, "Subject", page = "#set page(paper: \"a4\", flipped: true)", size = "11pt"))
  expect_identical(roomy$forms, data.frame(asked = "auto", heading = "", columns = "Subject"))
})

# A table with three topic columns whose values are long: a part of several
# words, a treatment of two long words, and a subject of one.
long_topics <- function() {
  d <- part_treatment_subject()
  d$Part <- paste(d$Part, "of the study as planned")
  d$Treatment <- paste("Pharmacokinetically equivalent", d$Treatment)
  d$Subject <- paste0("Subject-AAAAAAAA-", d$Subject)
  d
}

# A table with three topic columns whose outermost value is of many short
# words: it fits a narrow column, in many lines.
wordy_topics <- function() {
  d <- part_treatment_subject()
  d$Part <- paste(d$Part, "of the study as it was planned in the protocol and in all of its amendments")
  d
}

test_that("an \"auto\" table takes the first form it is not refused in, from every topic column a column on", {
  skip_typst_compile_tests()
  topics <- c("Part", "Treatment", "Subject")
  # Short values on a narrow page and on a wide one; values of long words
  # on pages from narrow to wide; a value of many short words, which wraps
  # where its column is narrowed, on a high page and on a low one.
  cases <- rbind(
    data.frame(values = "short", width = c(5.5, 12), height = 14),
    data.frame(values = "long", width = c(5.5, 8, 12, 18), height = 14),
    data.frame(values = "wordy", width = 9, height = c(14, 4.5))
  )
  fixtures <- list(short = part_treatment_subject(), long = long_topics(), wordy = wordy_topics())
  chosen <- integer(nrow(cases))
  reasons <- character(0)
  for (k in seq_len(nrow(cases))) {
    d <- fixtures[[cases$values[[k]]]]
    page <- sprintf("#set page(width: %scm, height: %scm, margin: 0.8cm)", cases$width[[k]], cases$height[[k]])
    attr(d, "tabtibble_topic_layout") <- "auto"
    auto <- compile_typst_forms(typst_table_document(d, topics, page = page))
    expect_identical(auto$forms$asked, "auto")
    form <- lengths(strsplit(auto$forms$heading, "+", fixed = TRUE))
    chosen[[k]] <- form
    expect_identical(c(auto$forms$heading, auto$forms$columns), c(paste(topics[seq_len(3) <= form], collapse = "+"), paste(topics[seq_len(3) > form], collapse = "+")))
    # Every form before it is refused, for a topic column.
    for (before in seq_len(form) - 1L) {
      attr(d, "tabtibble_topic_layout") <- form_layout(before, 3L)
      refused <- compile_typst(typst_table_document(d, topics, page = page))
      expect_false(refused$status == 0L)
      expect_match(refused$output[[1]], "^error: assertion failed: tabtibble: .*topic column")
      reasons <- c(reasons, if (grepl("is too tall for the page", refused$output[[1]], fixed = TRUE)) "tall" else "narrow")
    }
    # And it is the table that the layout of that form gives.
    attr(d, "tabtibble_topic_layout") <- form_layout(form, 3L)
    expect_identical(word_places(auto$pages), word_places(compile_typst_table(d, topics, page = page)))
  }
  # Short values keep their innermost topic column on the narrow page; long
  # words take a topic column fewer with each wider page; the value that
  # wraps is a column on the high page and in the heading line on the low.
  expect_identical(chosen, c(2L, 0L, 3L, 2L, 1L, 0L, 0L, 1L))
  # The forms passed over were refused for both reasons.
  expect_identical(sort(unique(reasons)), c("narrow", "tall"))
})

test_that("an \"auto\" table passes over a form whose tallest heading line and tallest value do not fit a page together", {
  skip_typst_compile_tests()
  # The first part has a name of three lines in the heading line, over a
  # treatment of one line; the second a name of one line, over a treatment
  # of five lines in its column. The page has 95pt between its margins.
  lorem <- c("lorem", "ipsum", "dolor", "sit", "amet")
  d <- data.frame(
    Part = rep(c(paste(c("P1", rep(lorem, length.out = 26)), collapse = " "), "P2"), each = 2),
    Treatment = rep(c("T1", paste(c("T2", rep(lorem, length.out = 34)), collapse = " ")), each = 2),
    Subject = sprintf("S%d", 1:4),
    time = sprintf("t%d", 1:4),
    id = sprintf("r%03d", 1:4)
  )
  topics <- c("Part", "Treatment", "Subject")
  page <- "#set page(width: 345pt, height: 140pt, margin: 22.5pt)"
  # With every topic column a column the table is refused: a part's name is
  # too tall in its column.
  attr(d, "tabtibble_topic_layout") <- "column"
  expect_match(refusal_message(compile_typst(typst_table_document(d, topics, page = page))), "is too tall for the page", fixed = TRUE)
  # With the part in the heading line it is laid out when that is asked
  # for: each group's own line and value fit a page.
  attr(d, "tabtibble_topic_layout") <- form_layout(1L, 3L)
  expect_identical(length(compile_typst_table(d, topics, page = page)), 3L)
  # "auto" tries that form with the first part's line and the second part's
  # treatment together, which no page holds, and takes the next one: the
  # treatment in the heading line too. It is that form's table.
  attr(d, "tabtibble_topic_layout") <- "auto"
  auto <- compile_typst_forms(typst_table_document(d, topics, page = page))
  expect_identical(auto$forms, data.frame(asked = "auto", heading = "Part+Treatment", columns = "Subject"))
  attr(d, "tabtibble_topic_layout") <- form_layout(2L, 3L)
  expect_identical(word_places(auto$pages), word_places(compile_typst_table(d, topics, page = page)))
  expect_identical(unlist(lapply(auto$pages, function(pg) pg$text[pg$text %in% d$id])), d$id)
})

test_that("an \"auto\" table has its marks, its labels and its widths in the form it takes", {
  skip_typst_compile_tests()
  # With room, on a page of seven rows: every topic column a column, and a
  # mark on every repeat.
  d <- subject_groups(c(10, 10))
  attr(d, "tabtibble_topic_layout") <- "auto"
  roomy <- compile_typst_forms(typst_table_document(d, "Subject", page = seven_row_page))
  expect_identical(roomy$forms, data.frame(asked = "auto", heading = "", columns = "Subject"))
  expect_identical(expect_topic_lines(roomy$pages, d, "Subject", continued = "(continued)"), c(7L, 7L, 6L))
  # Too narrow for the part as a column: the part in the heading line, and
  # the table that the layout of that form gives, with the same attributes:
  # the line names its column, another mark, a width that is a share of the
  # table's.
  topics <- c("Part", "Treatment", "Subject")
  page <- "#set page(width: 12cm, height: 8cm, margin: 0.8cm)"
  settings <- list(
    list(tabtibble_topic_labels = TRUE),
    list(tabtibble_topic_continued = "(cont.)"),
    list(tabtibble_topic_continued = ""),
    list(tabtibble_widths = c(time = "1fr", id = "15%"))
  )
  for (setting in settings) {
    d <- long_topics()
    attr(d, names(setting)) <- setting[[1]]
    attr(d, "tabtibble_topic_layout") <- "auto"
    auto <- compile_typst_forms(typst_table_document(d, topics, page = page))
    expect_identical(auto$forms, data.frame(asked = "auto", heading = "Part", columns = "Treatment+Subject"))
    attr(d, "tabtibble_topic_layout") <- c("header", "column", "column")
    expect_identical(word_places(auto$pages), word_places(compile_typst_table(d, topics, page = page)))
    # What the setting is for is on the pages.
    said <- word_places(auto$pages)$text
    expect_identical("Part:" %in% said, identical(names(setting), "tabtibble_topic_labels"))
    expect_identical("(cont.)" %in% said, identical(setting[[1]], "(cont.)"))
    expect_identical("(continued)" %in% said, !identical(names(setting), "tabtibble_topic_continued"))
  }
})

test_that("each \"auto\" table of a document finds its own form, also in the columns of a page", {
  skip_typst_compile_tests()
  # On a page of two columns, each 6cm wide: a table of short values keeps
  # its topic columns, and the one after it, of long values, keeps one.
  short <- part_treatment_subject()
  long <- long_topics()
  long$id <- sub("r", "q", long$id, fixed = TRUE)
  attr(short, "tabtibble_topic_layout") <- "auto"
  attr(long, "tabtibble_topic_layout") <- "auto"
  topics <- c("Part", "Treatment", "Subject")
  page <- "#set page(width: 14cm, height: 9cm, margin: 0.8cm, columns: 2)"
  compiled <- compile_typst_forms(c(typst_table_document(short, topics, page = page), typst_table_document(long, topics)[-(1:3)]))
  expect_identical(
    compiled$forms,
    rbind(
      data.frame(asked = "auto", heading = "", columns = "Part+Treatment+Subject"),
      data.frame(asked = "auto", heading = "Part+Treatment", columns = "Subject")
    )
  )
  # It is the document of the two tables in the layouts of those forms.
  attr(short, "tabtibble_topic_layout") <- "column"
  attr(long, "tabtibble_topic_layout") <- c("header", "header", "column")
  forced <- compile_typst(c(typst_table_document(short, topics, page = page), typst_table_document(long, topics)[-(1:3)]))
  expect_silent_typst_compile(forced)
  expect_identical(word_places(compiled$pages), word_places(forced$pages))
})

test_that("an \"auto\" table whose cells cannot be read one by one puts every topic column in the heading line", {
  skip_typst_compile_tests()
  # A raw column whose cells are table cells of their own, on a page with
  # room for the topic column: the form is not looked for, and the table
  # takes the one that is never refused.
  d <- subject_groups(c(3, 3))
  d$time <- "#table.cell(inset: 8pt)[t]"
  attr(d, "tabtibble_typst_raw") <- "time"
  attr(d, "tabtibble_topic_layout") <- "auto"
  page <- "#set page(width: 14cm, height: 12cm, margin: 0.8cm)"
  auto <- compile_typst_forms(typst_table_document(d, "Subject", page = page))
  expect_identical(auto$forms, data.frame(asked = "auto", heading = "Subject", columns = ""))
  attr(d, "tabtibble_topic_layout") <- "header"
  expect_identical(word_places(auto$pages), word_places(compile_typst_table(d, "Subject", page = page)))
  # The same table with the column as text finds its form: a column.
  attr(d, "tabtibble_typst_raw") <- NULL
  attr(d, "tabtibble_topic_layout") <- "auto"
  expect_identical(
    compile_typst_forms(typst_table_document(d, "Subject", page = page))$forms,
    data.frame(asked = "auto", heading = "", columns = "Subject")
  )
})

test_that("a table measured from its cells has its column header in the header's row, and the other cells under it", {
  skip_typst_compile_tests()
  # A document's rule for the column header's row is a rule for the header
  # and for the room its cells ask for, and not for the cells of the rows
  # under it: the table measured from its cells is as wide as the whole
  # table measured, with a topic column (121.61pt without a rule) and with
  # a heading line over two topic columns (195.9pt without one).
  page <- "#set page(width: 14cm, height: 8cm, margin: 0.8cm)"
  d <- subject_groups(c(10, 10))
  expect_table_width(d, "Subject", "127.29pt", from = "cells", page = c(page, bold_header_row))
  expect_table_width(d, "Subject", "88.81pt", from = "cells", page = c(page, small_header_row))
  d <- part_treatment_subject()
  attr(d, "tabtibble_topic_layout") <- c("header", "column", "column")
  attr(d, "tabtibble_topic_labels") <- TRUE
  topics <- c("Part", "Treatment", "Subject")
  expect_table_width(d, topics, "195.9pt", from = "cells")
  expect_table_width(d, topics, "208.31pt", from = "cells", page = c(page, bold_header_row))
  expect_table_width(d, topics, "133.68pt", from = "cells", page = c(page, small_header_row))
})

test_that("a rule for the column header's row that widens its text does not make a topic column's words refused", {
  skip_typst_compile_tests()
  # A topic column's values show in the body, and their words are checked
  # as the body shows them, by the check and by the "auto" probe alike; a
  # rule for the header's row does not apply to them.
  d <- data.frame(T1 = sprintf("L1%s%d", strrep("v", 6), (0:11) %/% 4))
  for (j in 1:5) d[[sprintf("Concentration%d", j)]] <- (1:12) %% 7 + j
  d$id <- sprintf("r%02d", 1:12)
  rules <- c(
    "#show table.cell.where(y: 0): strong",
    "#show table.cell.where(y: 0): set text(weight: \"bold\")",
    "#show table.cell.where(y: 0): set text(size: 14pt)",
    "#show table.cell.where(y: 0): set text(weight: \"bold\", size: 16pt)"
  )
  for (rule in rules) {
    for (width in c(5.5, 6.5, 7.5, 8.5, 10)) {
      page <- c(sprintf("#set page(width: %sin, height: 11in, margin: 1.25in)", width), rule, "#set text(size: 11pt)")
      auto <- d
      attr(auto, "tabtibble_topic_layout") <- "auto"
      # The "auto" table is never refused, and is the table its form gives.
      found <- compile_typst_forms(c(page, typst_table_source(auto, "T1")))
      form <- if (found$forms$heading == "T1") 1L else 0L
      forced <- d
      attr(forced, "tabtibble_topic_layout") <- form_layout(form, 1L)
      alone <- compile_typst(c(page, typst_table_source(forced, "T1")))
      expect_silent_typst_compile(alone)
      expect_identical(word_places(found$pages), word_places(alone$pages))
    }
  }
  # A "column" table whose values fit their column is not refused under a
  # rule that makes the header's text wider than the values.
  wide_header <- d[c("T1", "Concentration1", "id")]
  expect_silent_typst_compile(compile_typst(c(
    "#set page(width: 4.5in, height: 6in, margin: 0.5in)", "#show table.cell.where(y: 0): set text(size: 20pt)",
    "#set text(size: 11pt)", typst_table_source(wide_header, "T1")
  )))
})

test_that("stated limit: a rule for the first body row by its number is the style a topic column's words are checked in", {
  skip_typst_compile_tests()
  # Pins the limit stated in ?render_typst_table: the words of a topic
  # column are measured as the first row under the column header shows
  # them, so a rule that makes that row's text wider refuses a "column"
  # table whose values fit the body's text. A change here is a change of
  # the stated limit.
  d <- data.frame(T1 = sprintf("L1%s%d", strrep("v", 6), (0:11) %/% 4))
  for (j in 1:5) d[[sprintf("Concentration%d", j)]] <- (1:12) %% 7 + j
  d$id <- sprintf("r%02d", 1:12)
  page <- c("#set page(width: 8.5in, height: 11in, margin: 1.25in)", "#set text(size: 11pt)")
  expect_silent_typst_compile(compile_typst(c(page, typst_table_source(d, "T1"))))
  refused <- compile_typst(c(page, "#show table.cell.where(y: 1): set text(size: 14pt, weight: \"bold\")", typst_table_source(d, "T1")))
  expect_true(refused$status != 0L)
  expect_match(paste(refused$output, collapse = " "), "the topic column \"T1\" is narrower than the longest word of its values", fixed = TRUE)
})
