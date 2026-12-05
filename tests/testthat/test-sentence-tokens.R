test_that("a DOI protects its internal periods and leaves a trailing boundary available", {
  sentences <- c("See DOI 10.1000/ABC.Def.", "Also see https://doi.org/10.1000/ABC.Def.", "He left.")
  r <- reflow(paste(sentences, collapse = " "), repair.unmarked = FALSE, layout = "ignore")

  # Bare identifiers and the resolver URL both stay intact, with separate audit labels.
  expect_identical(r$text, sentences)
  expect_identical(r$audit$choice[r$audit$rule == "S_DOI"], c("keep", "keep"))
  expect_identical(r$audit$choice[r$audit$rule == "S_URL_EMAIL"], rep("keep", 3L))
})

test_that("leading decimal points and numeric separators stay with their numbers", {
  sentences <- c("Values include .5, 1,000.00 and 3.14.", "Version v1.2.3 connects to 192.0.2.1.", "Next item.")
  r <- reflow(paste(sentences, collapse = " "), repair.unmarked = FALSE, layout = "ignore")

  # Each decimal point is protected, including the point before the first digit in .5.
  expect_identical(r$text, sentences)
  expect_identical(r$audit$choice[r$audit$rule == "S_DECIMAL"], rep("keep", 8L))
})

test_that("a leading list label stays with its item and a prose number can end a sentence", {
  lines <- c("1. First example.", "1.2. Another example.", "Item 2. Next item.")
  r <- reflow(lines, repair.unmarked = FALSE, layout = "ignore")

  # Recognise line-initial labels even within a paragraph and leave the prose boundary at Item 2.
  labels <- r$audit[r$audit$rule == "S_LIST_LABEL", , drop = FALSE]
  expect_identical(r$text, c(lines[1:2], "Item 2.", "Next item."))
  expect_identical(labels$id, c("1:2:sentence", "2:4:sentence"))
  expect_identical(labels$choice, c("keep", "keep"))
})
