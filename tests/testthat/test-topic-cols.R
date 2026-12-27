test_that("validate_topic_cols defaults to empty character vectors when NULL", {
  tables <- list(data.frame(a = 1), data.frame(a = 2))
  out <- validate_topic_cols(tables, NULL)
  expect_identical(out, list(character(0), character(0)))
})

test_that("validate_topic_cols treats a NULL element as empty", {
  tables <- list(data.frame(a = 1))
  out <- validate_topic_cols(tables, list(NULL))
  expect_identical(out, list(character(0)))
})

test_that("validate_topic_cols errors on length mismatch", {
  tables <- list(data.frame(a = 1), data.frame(a = 2))
  expect_error(validate_topic_cols(tables, list("a")), regexp = "same length")
})

test_that("validate_topic_cols errors on a non-character element", {
  tables <- list(data.frame(a = 1))
  expect_error(validate_topic_cols(tables, list(1)), regexp = "`topic_cols[[1]]` must be a character vector", fixed = TRUE)
})

test_that("validate_topic_cols errors when a table is not a data.frame", {
  tables <- list("not a data.frame")
  expect_error(validate_topic_cols(tables, list("a")), regexp = "only supported for data.frame tables")
})

test_that("validate_topic_cols errors when a named column is missing", {
  tables <- list(data.frame(a = 1))
  expect_error(validate_topic_cols(tables, list("b")), regexp = "`topic_cols\\[\\[1\\]\\]` names columns not present in the table: .b.")
})

test_that("validate_topic_cols errors when the rows of a group are not together, and names the table", {
  tables <- list(data.frame(subject = "S1"), data.frame(subject = c("S1", "S2", "S1"), value = 1:3))
  expect_error(
    validate_topic_cols(tables, list("subject", "subject")),
    regexp = 'Table 2: `x` has rows of one topic group in separate runs (subject = "S1")',
    fixed = TRUE,
    class = "topictable_error_topic_cols_split"
  )
})

test_that("validate_topic_cols accepts groups in any order, not only sorted ones", {
  tables <- list(data.frame(subject = c("S2", "S2", "S1"), value = 1:3))
  expect_identical(validate_topic_cols(tables, list("subject")), list("subject"))
})

test_that("validate_topic_cols accepts a sorted table and passes topic_cols through", {
  tables <- list(data.frame(subject = c("S1", "S1", "S2"), value = 1:3))
  out <- validate_topic_cols(tables, list("subject"))
  expect_identical(out, list("subject"))
})

test_that("validate_topic_cols accepts an empty (0-row) table", {
  tables <- list(data.frame(subject = character(0), value = numeric(0)))
  out <- validate_topic_cols(tables, list("subject"))
  expect_identical(out, list("subject"))
})

test_that("new_tab_tibble validates topic_cols and stores them", {
  d <- data.frame(subject = c("S1", "S1", "S2"), value = 1:3)
  d_tab <- new_tab_tibble(
    tibble::tibble(table = list(d), caption = "x", topic_cols = list("subject"))
  )
  expect_identical(d_tab$topic_cols, list("subject"))
})

test_that("new_tab_tibble defaults topic_cols to empty when absent", {
  d_tab <- new_tab_tibble(tibble::tibble(table = list(data.frame(a = 1)), caption = "x"))
  expect_identical(d_tab$topic_cols, list(character(0)))
})

test_that("new_tab_tibble surfaces the error for a group in separate runs", {
  d <- data.frame(subject = c("S2", "S1", "S2"), value = 1:3)
  expect_error(
    new_tab_tibble(tibble::tibble(table = list(d), caption = "x", topic_cols = list("subject"))),
    class = "topictable_error_topic_cols_split"
  )
})

test_that("validate_topic_cols checks the topic columns only, whatever else the table and the session have", {
  d <- data.frame(subject = c("S1", "S2"))
  d$several <- matrix(1:4, 2)
  old <- options(topictable.options = list(nonsense = 1))
  on.exit(options(old))
  expect_identical(validate_topic_cols(list(d), list("subject")), list("subject"))
  expect_error(
    validate_topic_cols(list(d), list(c("subject", "subject"))),
    regexp = "^Table 1: `topic_cols` names column\\(s\\) more than once",
    class = "topictable_error_topic_cols"
  )
})
