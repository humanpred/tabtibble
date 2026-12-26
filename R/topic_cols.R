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

# The topic columns of the `idx`-th table. topictable's error for columns it
# does not take is kept, with its class, and says which table it is about.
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
  tryCatch(
    topictable::topic_table(table, topic_cols = topic_cols),
    topictable_error = function(e) {
      e$message <- sprintf("Table %d: %s", idx, conditionMessage(e))
      stop(e)
    }
  )
  topic_cols
}
