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
# * `data-words`: the words of each other column, its name among them;
# * `names`: the names of the columns, topic columns first, for the wrapper's
#   record; `caption` and `label`;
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
  string_or_none <- function(x) if (is.null(x)) "none" else .typst_string(x)
  facts <- c(
    sprintf("    data-words: %s,", .typst_array(m$data_words)),
    sprintf("    names: %s,", .typst_array(.typst_string(c(m$topic_cols, m$data_cols)))),
    sprintf("    caption: %s, label: %s,", string_or_none(m$caption), string_or_none(label))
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
    sprintf("    topics: %d, first: %d, last: %d,", m$n_topic, m$first, m$last),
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

# The call of a table with topic columns as a member of a page wrapper: as
# `.typst_topic_auto_call()` writes it, with the form the wrapper decided in
# place of the one the table finds, for whichever forms the table can take.
#
# @param m The facts of the table (`.typst_table_parts()`'s `member`).
# @returns A character vector of Typst source lines (code, not markup).
# @keywords internal
.typst_page_member_call <- function(m) {
  columns <- m$first < m$n_topic
  strict <- function(real) sprintf("if strict { %s } else { tabtibble-topic-plain }", real)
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
    sprintf("    %s,", if (columns) strict("tabtibble-topic-first.with(id, form + 1)") else "tabtibble-topic-plain"),
    sprintf("    %s,", if (columns) strict("tabtibble-topic-more.with(id, starts, form + 1)") else "tabtibble-topic-plain"),
    sprintf(
      "    %s,",
      if (columns) strict(if (m$asks) "tabtibble-topic-head.with(claim: claim)" else "tabtibble-topic-head") else "tabtibble-topic-plain"
    ),
    sprintf("    %s,", line),
    "  )",
    if (m$marked_lines) .typst_topic_line_done(),
    "})"
  )
}
