# Quarto table labels: validation of user-supplied labels, and a stable
# fallback derivation (slug + short hash) for tables that don't supply one.
#
# The hash uses a base R (dependency-free) rolling hash rather than `digest`,
# since label derivation is on the core, always-invoked path of
# `new_tab_tibble()` and does not need cryptographic strength -- only
# stability across sessions and a low collision rate for the small number of
# captions a report table list typically holds.

.valid_label_regex <- "^[A-Za-z0-9_-]+$"

#' Validate a user-supplied Quarto table label
#'
#' @param x A character scalar: the candidate label (without the `tbl-`
#'   prefix).
#' @returns `x`, invisibly, if valid; otherwise throws.
#' @keywords internal
validate_label <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    stop("`label` must be a non-missing, non-empty character scalar.", call. = FALSE)
  }
  if (grepl("^tbl-", x)) {
    stop(
      sprintf("`label` must not include the 'tbl-' prefix (got %s); it is added automatically.", sQuote(x)),
      call. = FALSE
    )
  }
  if (!grepl(.valid_label_regex, x)) {
    stop(
      sprintf("`label` must contain only letters, digits, '-', and '_' (got %s).", sQuote(x)),
      call. = FALSE
    )
  }
  invisible(x)
}

# Stop where a caption is missing: it would be written as "NA".
validate_caption <- function(caption) {
  missing_caption <- which(is.na(caption))
  if (length(missing_caption) > 0) {
    stop(
      sprintf(
        "`caption` must not be missing (NA), as for table %s; use \"\", and a `label`, for a table without a caption.",
        paste(missing_caption, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(caption)
}

# A deterministic base-31 rolling hash, reduced mod 2^24 and formatted as 6
# hex digits. Not cryptographic; only needs to be stable and low-collision
# for the caption text of one report's tables.
.label_hash <- function(x) {
  bytes <- utf8ToInt(enc2utf8(x))
  h <- 0
  for (b in bytes) {
    h <- (h * 31 + b) %% 16777216
  }
  sprintf("%06x", as.integer(h))
}

.slugify_caption <- function(x) {
  s <- tolower(enc2utf8(x))
  s <- gsub("[^a-z0-9]+", "-", s)
  s <- gsub("^-+|-+$", "", s)
  # `validate_label()` refuses a label with the prefix "tbl-".
  s <- sub("^(tbl(-|$))+", "", s)
  if (nchar(s) > 40) {
    s <- substr(s, 1, 40)
    s <- gsub("-+$", "", s)
  }
  s
}

#' Derive a stable Quarto label from a caption
#'
#' Combines a slugified caption with a short deterministic hash of the full
#' caption text, so re-rendering the same caption always produces the same
#' label (no randomness), while two different captions that slugify the same
#' way (or a caption with no alphanumeric characters) still get distinct,
#' non-empty labels.
#'
#' @param caption A character scalar.
#' @returns A character scalar: a valid label without the `tbl-` prefix.
#' @keywords internal
derive_label <- function(caption) {
  caption <- as.character(caption)
  slug <- .slugify_caption(caption)
  hash <- .label_hash(caption)
  if (nzchar(slug)) paste0(slug, "-", hash) else hash
}
