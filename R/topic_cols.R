# Validation for the optional `topic_cols` tab_tibble column: a list column,
# one character vector per table, naming the columns (in outer-to-inner
# order) whose values the "typst" backend prints once for each group of
# rows (see `as_topic_table()`).

#' Validate and normalize a `topic_cols` list column against its tables
#'
#' @param tables A `tab_list` (or plain list of tables).
#' @param topic_cols A list the same length as `tables`, or `NULL` (treated
#'   as all-empty).
#' @returns A list the same length as `tables`, each element a (possibly
#'   empty) character vector that [topictable::topic_table()] takes for its
#'   table.
#' @keywords internal
validate_topic_cols <- function(tables, topic_cols) {
  n <- length(tables)
  if (is.null(topic_cols)) {
    return(rep(list(character(0)), n))
  }
  if (length(topic_cols) != n) {
    stop("`topic_cols` must be the same length as the number of tables.", call. = FALSE)
  }
  lapply(seq_len(n), function(idx) validate_table_topic_cols(tables[[idx]], topic_cols[[idx]], idx))
}

# The topic columns of the `idx`-th table. topictable checks them, on their
# own: what it takes for the other columns, and the options of the session,
# matter only to the "typst" backend, when the table is printed.
validate_table_topic_cols <- function(table, topic_cols, idx) {
  if (length(topic_cols) == 0) {
    return(character(0))
  }
  if (!is.data.frame(table)) {
    stop(
      sprintf("`topic_cols` is only supported for data.frame tables; row %d is not a data.frame.", idx),
      call. = FALSE
    )
  }
  if (!is.character(topic_cols)) {
    stop(sprintf("`topic_cols[[%d]]` must be a character vector (or NULL).", idx), call. = FALSE)
  }
  missing_cols <- setdiff(topic_cols, names(table))
  if (length(missing_cols) > 0) {
    stop(
      sprintf(
        "`topic_cols[[%d]]` names columns not present in the table: %s",
        idx, paste(sQuote(missing_cols), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  tryCatch(
    topictable::topic_table(
      table[names(table) %in% topic_cols],
      topic_cols = topic_cols, options = topictable::topictable_options()
    ),
    topictable_error = function(e) stop_for_table(e, idx)
  )
  topic_cols
}

# Signal a topictable error again, with its class, and with the table it is
# about: its number, or its caption.
stop_for_table <- function(e, table) {
  e$message <- sprintf("Table %s: %s", if (is.numeric(table)) table else dQuote(table, FALSE), conditionMessage(e))
  stop(e)
}
