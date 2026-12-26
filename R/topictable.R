# The "typst" backend writes its tables with the topictable package. What is
# here turns a table of a `tab_list`, with its `"tabtibble_*"` attributes, into
# a topictable table, and writes Typst source into a document.

# The `topictable::topic_table()` of a data.frame.
#
# @param x A data.frame, with any of the attributes that
#   `knit_print.tab_list()` documents.
# @param topic_cols Character vector of topic columns, outer to inner.
# @param caption The table's caption, or `NULL`. It names the table in the
#   errors of the Typst compiler; a caption without text names nothing.
as_topic_table <- function(x, topic_cols = character(0), caption = NULL) {
  caption <- as.character(caption)
  align <- attr(x, "tabtibble_align", exact = TRUE)
  topictable::topic_table(
    x,
    topic_cols = topic_cols,
    caption = if (any(grepl("[^[:space:]]", caption[!is.na(caption)]))) caption,
    # Topic columns are left-aligned, whatever the attribute says of them.
    align = if (is.null(names(align))) align else align[!(names(align) %in% topic_cols)],
    widths = attr(x, "tabtibble_widths", exact = TRUE),
    header_cols = attr(x, "tabtibble_header_cols", exact = TRUE),
    raw_cols = attr(x, "tabtibble_typst_raw", exact = TRUE),
    topic_layout = attr(x, "tabtibble_topic_layout", exact = TRUE),
    topic_labels = attr(x, "tabtibble_topic_labels", exact = TRUE),
    topic_continued = attr(x, "tabtibble_topic_continued", exact = TRUE)
  )
}

# Write lines of Typst source as a raw block, which Quarto passes to Typst as
# it is, and to no other format.
cat_typst <- function(lines) {
  cat("```{=typst}\n", paste(lines, collapse = "\n"), "\n```\n\n", sep = "")
}
