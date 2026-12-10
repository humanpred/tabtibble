# Synthetic tables of a given shape, for the page decision's tests: the
# lengths of their headers, words and cells and the number of their rows are
# what a decision depends on, and the text is filler.

# A page like a report's: US letter, 1.25in margins, 11pt text, and tables
# with 6pt insets and no stroke, in figures with tabtibble's rules (see
# `.typst_figure_rules()`).
page_report <- c(
  "#set page(paper: \"us-letter\", margin: 1.25in)",
  "#set text(size: 11pt)",
  "#set table(inset: 6pt, stroke: none)",
  .typst_figure_rules()
)

filler_words <- c("lorem", "ipsum", "dolor", "sit", "amet", "elit", "sed", "do")

# A word of `w` characters that starts with `stem`, of letters as wide as
# those of common text.
filler_word <- function(w, stem) {
  substr(paste0(stem, strrep("rationale", 4)), 1, w)
}

# Text of `n` characters: a word of `w` characters that starts with `stem`,
# then filler words no longer than it.
filler_text <- function(n, w, stem) {
  first <- filler_word(min(w, n), stem)
  if (n <= nchar(first)) {
    return(first)
  }
  filler <- filler_words[nchar(filler_words) <= max(w, 3)]
  trimws(substr(paste(c(first, rep(filler, 20)), collapse = " "), 1, n))
}

# `n` distinct words of `w` characters: letters, numbers, or a letter and a
# zero-padded number.
filler_codes <- function(n, w, letter) {
  if (w == 1) {
    return(LETTERS[seq_len(n)])
  }
  if (nchar(n) >= w) {
    return(formatC(seq_len(n), width = w, flag = "0"))
  }
  paste0(letter, formatC(seq_len(n), width = w - 1, flag = "0"))
}

# A number that tabtibble writes with `w` characters (it writes seven
# significant digits).
filler_number <- function(w) {
  as.numeric(c(
    "1", "12", "123", "1234", "12345", "12.345", "123.456", "1234.568",
    "0.1234568", "0.01234568", "0.001234568", "0.0001234568"
  )[[w]])
}

# A summary statistic's text of `len` characters whose first word has `w`:
# a number, then others in brackets.
filler_stat <- function(len, w) {
  words <- c(substr("123456789012", 1, w), "[45.6,", "78.9]", "(12.3)", "4.56")
  trimws(substr(paste(words, collapse = " "), 1, len))
}

# Raw Typst names of 19 and 10 characters, with break points after their
# periods.
dotted_names <- c(
  "#text(hyphenate: false)[lambda.#box()z.#box()time.#box()first]",
  "#text(hyphenate: false)[aucinf.#box()obs]"
)

# A text whose first word is cut by hyphens into pieces of at most `piece`
# characters, where Typst can break it; its length is kept.
hyphenate <- function(text, piece) {
  if (is.na(piece)) {
    return(text)
  }
  first <- strsplit(text, " ", fixed = TRUE)[[1]][[1]]
  for (i in seq(piece + 1, nchar(first), by = piece + 1)) substr(first, i, i) <- "-"
  sub("^[^ ]+", first, text)
}

# Which of `n` rows hold a column's long cell: `share` of them, evenly
# spread.
spread_rows <- function(n, share) {
  i <- seq_len(n)
  floor(i * share) > floor((i - 1) * share)
}

# The shape of a table's columns, one row per column:
# * `kind`: "topic" (a topic column), "name" (raw names with break points,
#   of 19 or 10 characters, and short plain ones), "text", "num" or "stat"
#   (a summary statistic's text);
# * `h` and `hw`: the length of the header and of its longest word;
# * `w` and `len`: the length of the longest word of a long cell and of the
#   whole cell;
# * `levels`: a topic column's number of values;
# * `share`: the share of rows with a long cell (or number), the others
#   short;
# * `piece`: where the long word is cut by hyphens (`NA` for no hyphen);
# * `raw`: whether a text column is raw Typst.
shape_spec <- function(kind, h, w, hw = h, len = w, levels = NA, share = 1, piece = NA, raw = FALSE) {
  data.frame(kind = kind, h = h, hw = hw, w = w, len = len, levels = levels, share = share, piece = piece, raw = raw)
}

# The `k`-th column of `n` rows of a shape (see `shape_spec()`).
shape_column <- function(k, n, s) {
  long <- spread_rows(n, s$share[[k]])
  w <- s$w[[k]]
  switch(s$kind[[k]],
    topic = filler_codes(s$levels[[k]], w, LETTERS[[k]])[ceiling(seq_len(n) * s$levels[[k]] / n)],
    name = ifelse(long, dotted_names[[if (w == 19) 1L else 2L]], ifelse(spread_rows(n, 0.5), dotted_names[[2]], "tlast")),
    text = ifelse(long, hyphenate(filler_text(s$len[[k]], w, letters[[k]]), s$piece[[k]]), "x"),
    num = ifelse(long, filler_number(w), filler_number(max(1, w - 4))),
    stat = ifelse(long, filler_stat(s$len[[k]], w), "1")
  )
}

# A table of `n` rows of a shape (see `shape_spec()`), with its topic
# columns labelled.
#
# @returns A list of the data.frame `d` and the names of its topic columns,
#   `topics`.
shape_table <- function(n, spec) {
  cols <- lapply(seq_len(nrow(spec)), shape_column, n = n, s = spec)
  names(cols) <- mapply(filler_text, spec$h, spec$hw, LETTERS[seq_len(nrow(spec))], USE.NAMES = FALSE)
  d <- as.data.frame(cols, check.names = FALSE)
  raw <- names(cols)[spec$kind == "name" | spec$raw]
  if (length(raw)) attr(d, "tabtibble_typst_raw") <- raw
  topics <- names(cols)[spec$kind == "topic"]
  if (length(topics)) attr(d, "tabtibble_topic_labels") <- TRUE
  list(d = d, topics = topics)
}

# A wide listing of `n_rows` rows: `topics` labelled topic columns
# ("Group1", ...) of `topic_words` words of `word_chars` letters (capitals
# when `upper`), a column of raw names with break points, `n_num` numeric
# columns and an escaped unit, every topic column "auto".
wide_listing <- function(topics, topic_words, word_chars, n_num, upper, n_rows = 16) {
  used <- if (upper) LETTERS else letters
  d <- data.frame(row = seq_len(n_rows))
  topic_cols <- paste0("Group", seq_len(topics))
  for (i in seq_len(topics)) {
    word <- paste(rep(strrep(used[i], word_chars), topic_words), collapse = " ")
    d[[topic_cols[i]]] <- paste(word, (seq_len(n_rows) - 1) %/% (n_rows / (2^i)) + 1)
  }
  d$row <- NULL
  d$Parameter <- rep(c(dotted_names[[2]], dotted_names[[1]], "cmax"), length.out = n_rows)
  for (j in seq_len(n_num)) {
    d[[paste0("Value", j)]] <- 12345.678 + j
  }
  d$Unit <- "h\\*ng\\/mL"
  attr(d, "tabtibble_topic_labels") <- TRUE
  attr(d, "tabtibble_topic_layout") <- stats::setNames(rep("auto", topics), topic_cols)
  attr(d, "tabtibble_typst_raw") <- c("Parameter", "Unit")
  d
}

# The 288 shapes of `wide_listing()`: every number of topic columns, words,
# word length and number of numeric columns, in capitals and in lower case.
wide_listing_shapes <- expand.grid(
  upper = c(TRUE, FALSE), topics = 1:3, topic_words = c(1, 3), word_chars = c(8, 14, 20, 30), n_num = c(1, 3, 5, 7, 9, 11)
)

# The topic layout of a table with `n_topics` topic columns that puts every
# one but the innermost in the heading line, or the only one.
header_layout <- function(n_topics) {
  if (n_topics == 1) "header" else c(rep("header", n_topics - 1), "column")
}

# The shape of a parameter map: names, a unit and a description.
map_spec <- function(w_unit) {
  shape_spec(c("name", "text", "text"), c(9, 4, 11), c(19, w_unit, 19), len = c(19, 22, 30), share = c(0.3, 0.46, 1))
}

# The shape of a listing with two topic columns, a numeric column with a
# long header, names, values and units.
listing_spec <- function(w_value) {
  shape_spec(
    c("topic", "topic", "num", "name", "num", "text"), c(4, 7, 25, 9, 5, 4), c(1, 2, 3, 19, w_value, 10),
    hw = c(4, 7, 10, 9, 5, 4), len = c(1, 2, 3, 19, w_value, 21), levels = c(2, 12, NA, NA, NA, NA), share = c(1, 1, 1, 0.1, 0.3, 0.72)
  )
}

# A table of a case (see `shape_case_wrapper()`).
shape_case_table <- function(t) {
  shape_table(t$n, t$spec)
}

# A wrapper of the tables of one case: each a `list(n, caption, spec)`, the
# caption's length in characters; its topic columns in `layout` ("auto",
# "column", or "header" for `header_layout()`).
shape_case_wrapper <- function(case, layout, label) {
  tables <- lapply(case, shape_case_table)
  for (k in seq_along(tables)) {
    n_topics <- length(tables[[k]]$topics)
    if (n_topics) attr(tables[[k]]$d, "tabtibble_topic_layout") <- if (layout == "header") header_layout(n_topics) else layout
  }
  typst_page_wrapper(
    lapply(tables, `[[`, "d"), lapply(tables, `[[`, "topics"),
    captions = vapply(vapply(case, `[[`, numeric(1), "caption"), filler_text, character(1), w = 8, stem = "Listing"),
    labels = sprintf("tbl-%s-%s-%d", label, layout, seq_along(tables))
  )
}
