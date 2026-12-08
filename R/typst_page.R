# A table as a member of a page wrapper: the table's definitions bound in one
# Typst dictionary, written before the wrapper at the top level, so that the
# wrapper can measure the table in each of its forms and the table itself,
# written later inside Quarto's figure, can be told the wrapper's decision.
#
# Typst evaluates a closure with the variables it saw where it was defined,
# so each member keeps its own table's data and functions, whichever tables
# are defined after it; the definitions of every table are the same ones the
# table has without a wrapper (see `.typst_table_parts()`), bound inside a
# code block instead of at the top level.
#
# The dictionary has:
#
# * `whole(form)`: the table in a form with plain cells (no markers, no
#   asserts, no marks): what the wrapper measures;
# * `topics`, `first`, `last`: the number of topic columns, and the first
#   and last form the table can take (one form for a layout given, every form
#   from all topic columns as columns for "auto");
# * `topic-words`, `topic-values`: the words and the values of each topic
#   column, as the table's own "auto" probe has them;
# * `data-words`: the words of each other column's values; `word-width`, the
#   width of the longest of some words as a body cell shows them (the
#   table's own `tabtibble-topic-word-width` where it has topic columns, the
#   one its check of them uses);
# * `head-words`: the words of each column's header (topic columns first),
#   measured in the header's row;
# * `line-words`: the words of each topic column's values as a heading line
#   shows them;
# * `names`: the names of the columns, topic columns first;
#   `caption` and `label`;
# * `write(decision)`: the table, written in `decision.form`. With
#   `decision.lenient` (the wrapper's last resort), a topic column that is
#   still a column is written with plain cells, which nothing refuses.
#
# @param parts The table's parts (`.typst_table_parts()`).
# @param name The Typst name of the member, unique among the tables written
#   before one wrapper.
# @param label The table's label, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_page_member <- function(parts, name, label = NULL) {
  m <- parts$member
  facts <- c(
    sprintf("    data-words: %s,", .typst_array(m$data_words)),
    sprintf("    head-words: %s,", .typst_array(m$head_words)),
    sprintf("    line-words: %s,", .typst_array(m$line_words)),
    sprintf("    names: %s,", .typst_array(.typst_string(c(m$topic_cols, m$data_cols)))),
    sprintf("    caption: %s, label: %s,", .typst_string_or_none(m$caption), .typst_string_or_none(label))
  )
  if (m$n_topic == 0) {
    call <- parts$call
    call[[1]] <- sub("^#", "", call[[1]])
    return(c(
      sprintf("#let %s = {", name),
      paste0("  let whole = ", call[[1]]),
      paste0("  ", call[-1]),
      "  (",
      "    whole: form => whole, topics: 0, first: 0, last: 0, topic-words: (), topic-values: (),",
      "    word-width: tabtibble-page-word-width,",
      facts,
      "    write: decision => whole,",
      "  )",
      "}"
    ))
  }
  defs <- parts$defs
  starts <- grepl("^#let tabtibble-", defs)
  stopifnot(!any(grepl("^#", defs[!starts])))
  defs[starts] <- sub("^#let ", "let ", defs[starts])
  columns <- m$first < m$n_topic
  c(
    sprintf("#let %s = {", name),
    paste0("  ", defs),
    "  (",
    "    whole: form => tabtibble-topic-table(",
    "      form, tabtibble-topic-plain, tabtibble-topic-plain, tabtibble-topic-plain, tabtibble-topic-plain,",
    "    ),",
    sprintf("    topics: %d, first: %d, last: %d, word-width: tabtibble-topic-word-width,", m$n_topic, m$first, m$last),
    sprintf(
      "    topic-words: %s, topic-values: tabtibble-topic-values,",
      if (columns) "tabtibble-topic-words" else "()"
    ),
    facts,
    "    write: decision => {",
    paste0("      ", .typst_page_member_call(m)),
    "    },",
    "  )",
    "}"
  )
}

# A Typst string literal, or `none` for `NULL`.
.typst_string_or_none <- function(x) {
  if (is.null(x)) "none" else .typst_string(x)
}

# A topic cell function of a member's call: the real one, or in the last
# resort (`strict` false) the plain one, which nothing refuses.
.typst_page_strict <- function(real) {
  sprintf("if strict { %s } else { tabtibble-topic-plain }", real)
}

# The call of a table with topic columns as a member of a page wrapper: as
# `.typst_topic_auto_call()` writes it, with the form the wrapper decided in
# place of the one the table finds, for whichever forms the table can take.
#
# @param m The facts of the table (`.typst_table_parts()`'s `member`).
# @returns A character vector of Typst source lines (code, not markup).
# @keywords internal
.typst_page_member_call <- function(m) {
  columns <- m$first < m$n_topic
  line <- if (!m$marked_lines) {
    "tabtibble-topic-plain"
  } else if (m$asks) {
    "tabtibble-topic-line.with(id, claim: claim)"
  } else {
    "tabtibble-topic-line.with(id)"
  }
  c(
    "layout(size => context {",
    "  let form = decision.form",
    "  let strict = not decision.at(\"lenient\", default: false)",
    if (m$asks) {
      c(
        "  let claim = tabtibble-topic-width(tabtibble-topic-table(",
        "    form,",
        "    tabtibble-topic-plain,",
        "    tabtibble-topic-plain,",
        sprintf("    %s,", if (columns) "tabtibble-topic-claim" else "tabtibble-topic-plain"),
        sprintf("    %s,", if (m$marked_lines) "tabtibble-topic-line-claim" else "tabtibble-topic-plain"),
        "  )) + 0.01pt <= size.width"
      )
    },
    "  let id = here()",
    if (columns) sprintf("  let starts = tabtibble-topic-starts(id, %d)", m$rows),
    .typst_topic_record("form", if (m$auto) "auto" else m$asked, m$caption),
    "  tabtibble-topic-table(",
    "    form,",
    sprintf("    %s,", if (columns) .typst_page_strict("tabtibble-topic-first.with(id, form + 1)") else "tabtibble-topic-plain"),
    sprintf("    %s,", if (columns) .typst_page_strict("tabtibble-topic-more.with(id, starts, form + 1)") else "tabtibble-topic-plain"),
    sprintf(
      "    %s,",
      if (columns) .typst_page_strict(if (m$asks) "tabtibble-topic-head.with(claim: claim)" else "tabtibble-topic-head") else "tabtibble-topic-plain"
    ),
    sprintf("    %s,", line),
    "  )",
    if (m$marked_lines) .typst_topic_line_done(),
    "})"
  )
}

#' Resolve how a printed tab_tibble chooses its page orientation
#'
#' @param page `NULL` (`"none"`), or the `"tabtibble_page"` attribute of a
#'   `tab_tibble` (or the `typst_page` argument of `knit_print.tab_list()`):
#'   `"none"`, `"auto"`, `"portrait"` or `"landscape"`. See
#'   `knit_print.tab_list()`.
#' @returns A single string.
#' @keywords internal
resolve_typst_page <- function(page = NULL) {
  if (is.null(page)) {
    return("none")
  }
  choices <- c("none", "auto", "portrait", "landscape")
  if (!is.character(page) || length(page) != 1 || is.na(page) || !(page %in% choices)) {
    stop(
      "`tabtibble_page` must be one of \"none\", \"auto\", \"portrait\" or \"landscape\".",
      call. = FALSE
    )
  }
  page
}

#' Resolve the wrap limit of the page orientation of a printed tab_tibble
#'
#' @param limit `NULL` (the default: the ratio of the heights of the text
#'   area of the page as it is and of the page flipped), or the
#'   `"tabtibble_page_limit"` attribute of a `tab_tibble` (or the
#'   `typst_page_limit` argument of `knit_print.tab_list()`): a single
#'   positive, finite number.
#' @returns The limit as Typst source: `auto`, or the number.
#' @keywords internal
resolve_typst_page_limit <- function(limit = NULL) {
  if (is.null(limit)) {
    return("auto")
  }
  if (!is.numeric(limit) || length(limit) != 1 || is.na(limit) || !is.finite(limit) || limit <= 0) {
    stop("`tabtibble_page_limit` must be a single positive, finite number.", call. = FALSE)
  }
  format(limit, digits = 15)
}

# The Typst source that opens a page wrapper around tables: the functions
# of the wrapper (`inst/typst/tabtibble-page.typ`), a member for each table
# (see `.typst_page_member()`), and the call of the wrapper, whose body is
# everything written until `.typst_page_close()`. Each table is written
# inside the body as a slot (`.typst_page_slot()`), which the wrapper
# replaces with the table in the form it decided.
#
# @param parts The parts of each table (`.typst_table_parts()`), a list.
# @param labels The label of each table (`NULL` elements for none).
# @param page,limit The resolved `tabtibble_page` and its limit.
# @returns A character vector of Typst source lines (without the fence).
# @keywords internal
.typst_page_open <- function(parts, labels, page, limit) {
  lib <- readLines(system.file("typst", "tabtibble-page.typ", package = "tabtibble", mustWork = TRUE), encoding = "UTF-8")
  member_names <- sprintf("tabtibble-page-member-%d", seq_along(parts))
  members <- unlist(lapply(seq_along(parts), function(i) .typst_page_member(parts[[i]], member_names[[i]], labels[[i]])))
  c(
    lib,
    members,
    sprintf("#tabtibble-page(%s, asked: %s, limit: %s)[", .typst_array(member_names), .typst_string(page), limit)
  )
}

# The Typst source that stands for the `index`-th table (from 1) in a page
# wrapper's body: an element of metadata, which shows nothing by itself and
# which the wrapper replaces with the table.
.typst_page_slot <- function(index) {
  sprintf("#metadata(%d)<tabtibble-page-slot>", index - 1L)
}

# The Typst source that closes a page wrapper.
.typst_page_close <- function() {
  "]"
}

# Whether a printed tab_list is written in a page wrapper: `page` is not
# "none", the document is rendered by Quarto with the "typst" backend, and
# every table is a data.frame printed by tabtibble itself. A caller that
# says it does not print at the top level of the document, where Typst
# cannot change the page, gets no wrapper, and a message of class
# `tabtibble_message_typst_page_not_top_level`; tables that tabtibble does
# not write itself (a `print_fun`, or an object of another package) get
# none either, with a message of class `tabtibble_message_typst_page_unavailable`.
typst_page_wrapped <- function(x, page, mode, backend, print_fun, top_level) {
  if (identical(page, "none") || !identical(mode, "quarto") || !identical(backend, "typst") || length(x) == 0) {
    return(FALSE)
  }
  if (!top_level) {
    typst_page_message(
      "tabtibble_message_typst_page_not_top_level",
      sprintf(
        "`tabtibble_page = \"%s\"` is not applied: the tables are not printed at the top level of the document (`typst_top_level = FALSE`), where Typst cannot change the page.",
        page
      )
    )
    return(FALSE)
  }
  if (!is.null(print_fun) || !all(vapply(x, is.data.frame, logical(1)))) {
    typst_page_message(
      "tabtibble_message_typst_page_unavailable",
      sprintf(
        "`tabtibble_page = \"%s\"` is not applied: it needs every table to be a data.frame printed by tabtibble (no `print_fun`).",
        page
      )
    )
    return(FALSE)
  }
  TRUE
}

typst_page_message <- function(class, text) {
  message(structure(
    class = c(class, "tabtibble_message_typst_page", "message", "condition"),
    list(message = paste0(text, "\n"), call = NULL)
  ))
}
