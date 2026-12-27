test_that("validate_label accepts a valid label", {
  expect_identical(validate_label("my-table_1"), "my-table_1")
})

test_that("validate_label rejects non-scalar/missing/empty input", {
  expect_error(validate_label(character(0)), regexp = "non-missing, non-empty character scalar")
  expect_error(validate_label(c("a", "b")), regexp = "non-missing, non-empty character scalar")
  expect_error(validate_label(NA_character_), regexp = "non-missing, non-empty character scalar")
  expect_error(validate_label(""), regexp = "non-missing, non-empty character scalar")
})

test_that("validate_label rejects the 'tbl-' prefix", {
  expect_error(validate_label("tbl-mytable"), regexp = "must not include the 'tbl-' prefix")
})

test_that("validate_label rejects characters outside [A-Za-z0-9_-]", {
  expect_error(validate_label("my table"), regexp = "letters, digits, '-', and '_'")
  expect_error(validate_label("my.table"), regexp = "letters, digits, '-', and '_'")
})

test_that("derive_label is stable (never random) for the same caption", {
  expect_identical(derive_label("Cars with 8 cylinders"), derive_label("Cars with 8 cylinders"))
})

test_that("derive_label produces a valid label", {
  expect_no_error(validate_label(derive_label("Cars with 8 cylinders")))
  expect_no_error(validate_label(derive_label("!!! only punctuation !!!")))
})

test_that("derive_label distinguishes captions that slugify to the same text", {
  # both slugify to "n" but differ in hashed content
  expect_false(identical(derive_label("N"), derive_label("n")))
})

test_that("derive_label falls back to the hash alone when the slug is empty", {
  label <- derive_label("!!! *** !!!")
  expect_no_error(validate_label(label))
  expect_match(label, "^[0-9a-f]{6}$")
})

test_that("derive_label truncates a slug longer than 40 characters, with no trailing dash", {
  caption <- paste(rep("word", 20), collapse = " ") # slugifies to 99 "word-word-..." characters
  label <- derive_label(caption)
  slug <- sub("-[0-9a-f]{6}$", "", label)
  expect_true(nchar(slug) <= 40)
  expect_false(endsWith(slug, "-"))
  expect_no_error(validate_label(label))
})

test_that("derive_label gives a valid label for a caption that starts with 'Tbl'", {
  for (caption in c("TBL: Summary", "Tbl 1 results", "tbl", "Tbl-tbl x", "tbl-")) {
    expect_no_error(validate_label(derive_label(caption)))
  }
  expect_match(derive_label("TBL: Summary"), "^summary-[0-9a-f]{6}$")
  expect_match(derive_label("tblx"), "^tblx-[0-9a-f]{6}$")
  x <- new_tab_tibble(tibble::tibble(table = list(data.frame(a = 1)), caption = "TBL: Summary"))
  expect_identical(new_tab_tibble(x)$label, x$label)
})

test_that("a missing caption is an error that names the table", {
  d <- tibble::tibble(table = list(data.frame(a = 1), data.frame(a = 2)), caption = c("One", NA))
  expect_error(new_tab_tibble(d), regexp = "`caption` must not be missing (NA), as for table 2;", fixed = TRUE)
  d$label <- c("one", "two")
  expect_error(new_tab_tibble(d), regexp = "as for table 2;", fixed = TRUE)
  expect_error(knit_print(new_tab_list(d$table), caption = c(NA, NA)), regexp = "as for table 1, 2;", fixed = TRUE)
  d$caption[2] <- ""
  expect_identical(new_tab_tibble(d)$caption, c("One", ""))
})
