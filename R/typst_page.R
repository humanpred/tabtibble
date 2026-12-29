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

# Whether a printed tab_list is written in a page wrapper: `page` is not
# "none", Quarto renders the document to Typst with the "typst" backend, and
# every table is a data.frame printed by tabtibble itself. A caller that says
# it does not print at the top level of the document, where Typst cannot
# change the page, gets no wrapper, and a message of class
# `tabtibble_message_typst_page_not_top_level`; tables that tabtibble does
# not write itself (a `print_fun`, or an object of another package) get
# none either, with a message of class `tabtibble_message_typst_page_unavailable`.
# Without Pandoc, as where source is printed at the console, that is Typst.
typst_page_wrapped <- function(x, page, mode, backend, print_fun, top_level) {
  if (identical(page, "none") || !identical(mode, "quarto") || !inherits(backend, "tabtibble_backend_typst") || length(x) == 0 ||
    !(is.null(knitr::pandoc_to()) || identical(detect_output_target(), "typst"))) {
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
