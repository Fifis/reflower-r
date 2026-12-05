test_that("a title introduces a name, while an attained degree can end a sentence", {
  # Use the package's usual abbreviation classes, including the title and the dotted degree.
  x <- "He called Dr. A. N. Other. He earned a Ph.D. Smith arrived."
  ordinary <- reflow(x, repair.unmarked = FALSE, layout = "ignore")
  conservative <- reflow(x, repair.unmarked = FALSE, layout = "ignore", aggressive = FALSE)

  expect_identical(ordinary$text, c("He called Dr. A. N. Other.", "He earned a Ph.D.", "Smith arrived."))
  expect_identical(conservative$text, c("He called Dr. A. N. Other.", "He earned a Ph.D. Smith arrived."))
  expect_identical(ordinary$audit$choice[ordinary$audit$rule == "S_ABBREVIATION_INTERNAL"], "keep")
  expect_identical(ordinary$audit$choice[ordinary$audit$rule == "S_DEGREE_END"], "split")
})

test_that("scientific and reference abbreviations survive physical line wrapping", {
  # An initial before a species name, a page reference and the formula for a new species appear in one sentence.
  x <- c("Compare E. coli, H. sapiens and the plant on p. 10, identified n.", "sp.", "in the field.")
  r <- reflow(x, repair.unmarked = FALSE, layout = "ignore")

  expect_identical(r$text, paste(x, collapse = " "))
  expect_identical(r$audit$choice[r$audit$rule == "S_SCIENTIFIC_ABBREVIATION"], c("keep", "keep"))
})

test_that("initials and geographic or institutional abbreviations coexist with true sentence ends", {
  sentences <- c("J. C. Maxwell met J.C. Maxwell.", "Take vitamin C.", "It helps.", "Choose class A.",
                 "An example follows.", "We visited Washington, D.C.", "It was warm.",
                 "The U.S.A. team played.", "Acme Co. Ltd. sponsored it.")
  r <- reflow(paste(sentences, collapse = " "), repair.unmarked = FALSE, layout = "ignore")

  expect_identical(r$text, sentences)
})

test_that("an author abbreviation stays with its parenthetical year", {
  sentences <- c("Smith et al. (2022).", "The claim stands.")
  r <- reflow(paste(sentences, collapse = " "), repair.unmarked = FALSE, layout = "ignore")

  expect_identical(r$text, sentences)
  expect_identical(r$audit$choice[r$audit$rule == "S_CONNECTIVE"], "keep")
})
