test_that("a matched parenthetical can contain terminal punctuation", {
  expected <- c("He left (as expected).", "He left (Why? Nobody knew.)", "Then he returned.")
  r <- reflow(paste(expected, collapse = " "), repair.unmarked = FALSE, layout = "ignore")

  # The question is part of the parenthesis. The full stop beside its closing bracket can end the host.
  expect_identical(r$text, expected)
  expect_identical(r$audit$choice[r$audit$rule == "S_PARENTHETICAL"], "keep")
})

test_that("balanced nested quotations support optional grouping", {
  expected <- c('He said "One. \u2018Two. Three.\u2019 Four."', "He left.")
  x <- paste(expected, collapse = " ")
  grouped <- reflow(x, group.quotes = TRUE, repair.unmarked = FALSE, layout = "ignore")
  separate <- reflow(x, repair.unmarked = FALSE, layout = "ignore")

  # Inner and outer boundaries are kept with the quoted speech only when the option is enabled.
  expect_identical(grouped$text, expected)
  expect_equal(sum(grouped$audit$rule == "S_QUOTE_GROUP"), 3L)
  expect_length(separate$text, 5L)
})

test_that("a reporting tag can follow an ellipsis and a capitalised pronoun can start fresh", {
  expected <- c("\u201cWait\u2026\u201d John whispered.", "\u201cNo.\u201d", "She wrote to Jan.")
  r <- reflow(paste(expected, collapse = " "), repair.unmarked = FALSE, layout = "ignore")

  expect_identical(r$text, expected)
  expect_identical(r$audit$choice[r$audit$rule == "S_DIALOGUE_TAG"], "keep")
})

test_that("unmatched openers leave subsequent sentence boundaries available", {
  x <- "He said \u201cOne. Two. Then he left (alone. Tomorrow he may return."
  r <- reflow(x, group.quotes = TRUE, repair.unmarked = FALSE, layout = "ignore")

  # An unmatched quote or bracket in OCR text does not enclose the remainder of the paragraph.
  expect_identical(r$text, c("He said \u201cOne.", "Two.", "Then he left (alone.", "Tomorrow he may return."))
})

test_that("spaced ellipses are single candidates with their original characters", {
  expected <- c("Wait . . .", "He left ....", "She waited . . . .")
  r <- reflow(paste(expected, collapse = " "), repair.unmarked = FALSE, layout = "ignore")

  # The first full stop anchors the internal ellipsis and the forced paragraph ending.
  expect_identical(r$text, expected)
  expect_identical(r$audit$rule, c("S_ELLIPSIS", "S_ELLIPSIS", "S_PARAGRAPH_END"))
  expect_identical(r$audit$column, c(6L, 20L, 36L))
})

test_that("quote opening and attached footnotes preserve the order of the source", {
  expected <- c("He stopped.", '"Come here."\u00b9', "Then he left.")
  r <- reflow(paste0(expected[1L], paste(expected[-1L], collapse = " ")),
              repair.unmarked = FALSE, layout = "ignore")

  # The opening mark follows a missing space. The superscript belongs to the quoted sentence.
  expect_identical(r$text, expected)
  expect_true("S_MISSING_SPACE" %in% r$audit$rule)

  outside <- c("He said \u201cGo\u201d.", "Then he left.")
  r <- reflow(paste(outside, collapse = " "), group.quotes = TRUE, repair.unmarked = FALSE, layout = "ignore")
  expect_identical(r$text, outside)
})
