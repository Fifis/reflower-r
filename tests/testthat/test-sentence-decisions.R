# Explicit abbreviation classes keep these tests independent of the package's evolving lists.
# TODO: Is this necessary? Maybe we should be testing these evolving lists?
.sentenceTestReflow <- function(x, aggressive = TRUE, audit = "all", mark = FALSE, group.quotes = FALSE) {
  a <- list(title = c("dr", "prof"), reference = "fig", connective = c("etc", "al"), flexible = "jan")
  # Disable unrelated layout and word-repair rules; this suite tests sentence decisions only.
  reflow(x, abbreviations = a, aggressive = aggressive, audit = audit, mark = mark,
         group.quotes = group.quotes, repair.unmarked = FALSE, layout = "ignore")
}

# Check both output and the rule that produced it, rather than segmentation alone.
.expectSentenceDecision <- function(result, rule, choice, ambiguous = TRUE) {
  rows <- result$audit[result$audit$kind == "sentence" & result$audit$rule == rule, , drop = FALSE]
  expect_true(nrow(rows) > 0L, info = paste("Missing rule:", rule))
  expect_true(all(rows$choice == choice))
  expect_true(all(rows$ambiguous == ambiguous))
}

test_that("URL and email punctuation is protected but trailing sentence punctuation is not", {
  r <- .sentenceTestReflow("See https://example.org/a?x=1. Next send mail to a.b@example.org. He left.")
  expect_identical(r$text, c("See https://example.org/a?x=1.", "Next send mail to a.b@example.org.", "He left."))
  .expectSentenceDecision(r, "S_URL_EMAIL", "keep")
  # Both a domain period and the URL query question mark must be audited.
  expect_true(any(grepl("punct=?", r$audit$evidence[r$audit$rule == "S_URL_EMAIL"], fixed = TRUE)))
  expect_equal(sum(r$audit$rule == "S_URL_EMAIL"), 4L)
})

test_that("decimal and version periods are protected and audited at their original coordinates", {
  r <- .sentenceTestReflow("Value 3.14 and version 1.2.3. Next item.")
  expect_identical(r$text, c("Value 3.14 and version 1.2.3.", "Next item."))
  .expectSentenceDecision(r, "S_DECIMAL", "keep", FALSE)
  expect_equal(sum(r$audit$rule == "S_DECIMAL"), 3L)
  expect_true("1:8:sentence" %in% r$audit$id)
})

test_that("embedded dots and intermediate initials are recorded without creating splits", {
  r <- .sentenceTestReflow("Read file.txt at example.org. U.S. Navy met J.R.R. Tolkien.")
  expect_identical(r$text, c("Read file.txt at example.org.", "U.S. Navy met J.R.R. Tolkien."))
  .expectSentenceDecision(r, "S_EMBEDDED_DOT", "keep")
  .expectSentenceDecision(r, "S_DOTTED_INITIAL", "keep")
  expect_equal(sum(r$audit$rule == "S_DOTTED_INITIAL"), 3L)
})

test_that("following punctuation and separated closing brackets veto a sentence boundary", {
  r <- .sentenceTestReflow("It contains etc., and more (word. ) Then another follows.")
  expect_identical(r$text, "It contains etc., and more (word. ) Then another follows.")
  .expectSentenceDecision(r, "S_FOLLOWING_PUNCT", "keep")
  .expectSentenceDecision(r, "S_SEPARATED_CLOSER", "keep")
})

test_that("ASCII and Unicode ellipses use sentence starters and the aggressive policy", {
  r <- .sentenceTestReflow("Wait... He left.")
  expect_identical(r$text, c("Wait...", "He left."))
  .expectSentenceDecision(r, "S_ELLIPSIS", "split")
  r <- .sentenceTestReflow("Well\u2026 perhaps.")
  expect_identical(r$text, "Well\u2026 perhaps.")
  .expectSentenceDecision(r, "S_ELLIPSIS", "keep")
  # A proper name is weaker evidence than a common sentence starter.
  x <- "Wait\u2026 John left."
  likely <- .sentenceTestReflow(x)
  conservative <- .sentenceTestReflow(x, aggressive = FALSE)
  expect_identical(likely$text, c("Wait\u2026", "John left."))
  expect_identical(conservative$text, x)
  .expectSentenceDecision(likely, "S_ELLIPSIS", "split")
  .expectSentenceDecision(conservative, "S_ELLIPSIS", "keep")
  expect_identical(.sentenceTestReflow("Wait... He left.", aggressive = FALSE)$text, c("Wait...", "He left."))
})

test_that("reporting verbs keep dialogue attributions with the quoted utterance", {
  r <- .sentenceTestReflow('"Why?" she asked. "Why?" He left.')
  expect_identical(r$text, c('"Why?" she asked.', '"Why?"', "He left."))
  .expectSentenceDecision(r, "S_DIALOGUE_TAG", "keep")
  .expectSentenceDecision(r, "S_EXCLAMATION_QUESTION", "split")
  # A bracket alone is not evidence of dialogue.
  r <- .sentenceTestReflow("(Why?) He asked a question.")
  expect_identical(r$text, c("(Why?)", "He asked a question."))
  expect_false("S_DIALOGUE_TAG" %in% r$audit$rule)
})

test_that("numeric periods distinguish possible list labels and sentence endings", {
  r <- .sentenceTestReflow("Item 2. Next item.")
  expect_identical(r$text, c("Item 2.", "Next item."))
  .expectSentenceDecision(r, "S_NUMBER_OR_LIST", "split")
  r <- .sentenceTestReflow("Item 2. examples follow.")
  expect_identical(r$text, "Item 2. examples follow.")
  .expectSentenceDecision(r, "S_NUMBER_OR_LIST", "keep")
})

test_that("lowercase sentence starts use physical wrap evidence only in aggressive mode", {
  x <- c("The work ended.", "another follows.")
  likely <- .sentenceTestReflow(x)
  conservative <- .sentenceTestReflow(x, aggressive = FALSE)
  expect_identical(likely$text, x)
  expect_identical(conservative$text, paste(x, collapse = " "))
  .expectSentenceDecision(likely, "S_LOWERCASE", "split")
  .expectSentenceDecision(conservative, "S_LOWERCASE", "keep")
  expect_match(likely$audit$evidence[likely$audit$rule == "S_LOWERCASE"], "new.physical=TRUE", fixed = TRUE)
  expect_identical(.sentenceTestReflow("A word. another follows.")$text, "A word. another follows.")
  expect_identical(.sentenceTestReflow("Done. i agree.")$text, c("Done.", "i agree."))
  expect_identical(.sentenceTestReflow("Done. i agree.", aggressive = FALSE)$text, "Done. i agree.")
})

test_that("missing spaces can be inferred while ordinary embedded lowercase dots are preserved", {
  likely <- .sentenceTestReflow("Done.Next item.")
  conservative <- .sentenceTestReflow("Done.Next item.", aggressive = FALSE)
  expect_identical(likely$text, c("Done.", "Next item."))
  expect_identical(conservative$text, "Done.Next item.")
  .expectSentenceDecision(likely, "S_MISSING_SPACE", "split")
  .expectSentenceDecision(conservative, "S_MISSING_SPACE", "keep")
  expect_identical(.sentenceTestReflow("Really?Yes!", aggressive = FALSE)$text, c("Really?", "Yes!"))
})

test_that("question and exclamation marks can end sentences before lowercase words", {
  r <- .sentenceTestReflow("Really? yes! Now go.")
  expect_identical(r$text, c("Really?", "yes!", "Now go."))
  rows <- r$audit[r$audit$rule == "S_EXCLAMATION_QUESTION", , drop = FALSE]
  expect_identical(rows$choice, c("split", "split"))
  expect_identical(rows$ambiguous, c(TRUE, FALSE))
})

test_that("closing-mark and default decisions retain their existing audit rules", {
  r <- .sentenceTestReflow("He left.\u201d Then another arrived. Eventually it ended.")
  expect_identical(r$text, c("He left.\u201d", "Then another arrived.", "Eventually it ended."))
  .expectSentenceDecision(r, "S_CLOSING_MARK", "split")
  .expectSentenceDecision(r, "S_DEFAULT", "split", FALSE)
})

test_that("new candidates preserve audit coordinates, filtering and the forced paragraph ending", {
  x <- c("  Value 3.14. Next", "item\u2026", "", "No final punctuation")
  r <- .sentenceTestReflow(x)
  filtered <- .sentenceTestReflow(x, audit = "ambiguous")
  marked <- .sentenceTestReflow(x, mark = TRUE)
  expect_identical(filtered$text, r$text)
  expect_identical(filtered$summary, r$summary)
  expect_identical(filtered$audit$id, r$audit$id[r$audit$ambiguous])
  expect_identical(marked$audit, r$audit)
  expect_identical(marked$summary, r$summary)
  expect_true("1:10:sentence" %in% r$audit$id)
  expect_equal(anyDuplicated(r$audit$id), 0L)
  expect_equal(sum(r$audit$rule == "S_PARAGRAPH_END"), 2L)
  expect_true("2:5:sentence" %in% r$audit$id)
})

test_that("expanded sentence rules preserve the existing abbreviation and quote grouping behaviours", {
  r <- .sentenceTestReflow(c("I met Prof. John C.", "Nash. He was driving a Ford model T.", "That was unexpected."))
  expect_identical(r$text, c("I met Prof. John C. Nash.", "He was driving a Ford model T.", "That was unexpected."))
  expect_identical(r$audit$rule, c("S_TITLE", "S_INITIAL", "S_DEFAULT", "S_INITIAL", "S_PARAGRAPH_END"))
  r <- .sentenceTestReflow("He said, \u201cOne. Two.\u201d Then left.", group.quotes = TRUE)
  expect_identical(r$text, c("He said, \u201cOne. Two.\u201d", "Then left."))
  expect_equal(sum(r$audit$rule == "S_QUOTE_GROUP"), 1L)
})

# Abbreviation classes should still take precedence over weak OCR evidence.
test_that("lowercase OCR recovery does not override known abbreviations", {
  r <- .sentenceTestReflow(c("The report cites etc.", "another example."))
  expect_identical(r$text, "The report cites etc. another example.")
  .expectSentenceDecision(r, "S_CONNECTIVE", "keep")
})

test_that("a missing space after a decimal does not split the number itself", {
  r <- .sentenceTestReflow("Value 3.14.Next item.")
  expect_identical(r$text, c("Value 3.14.", "Next item."))
  .expectSentenceDecision(r, "S_DECIMAL", "keep", FALSE)
  .expectSentenceDecision(r, "S_NUMBER_OR_LIST", "split")
})

test_that("Jan can end a sentence as a name or continue as a date", {
  # Jan is used twice as a personal name and once as a month abbreviation.
  sentences <- c("His name was Jan.", "Full name Paderewski Jan.", "He was not born on Jan. 31 in Kuryliwka.")
  x <- paste(sentences, collapse = " ")
  likely <- .sentenceTestReflow(x)
  conservative <- .sentenceTestReflow(x, aggressive = FALSE)

  # A bare capital tips the decision only in aggressive mode. The known starter and the date work in both modes.
  expect_identical(likely$text, sentences)
  expect_identical(likely$audit$choice[likely$audit$rule == "S_MONTH"], c("split", "split", "keep"))
  expect_identical(conservative$text, c(paste(sentences[1L], sentences[2L]), sentences[3L]))
  expect_identical(conservative$audit$choice[conservative$audit$rule == "S_MONTH"], c("keep", "split", "keep"))
})

test_that("month abbreviations use plausible days and years on either side", {
  # Use the default abbreviation list to exercise the two spellings for September.
  sentences <- c("The 12 Sept. London edition carried the story.", "It was printed in Sep. 2025.",
                 "The reprint appeared on Sept. 3rd.", "It sold out on 4 Sept.", "He wrote about it.")
  r <- reflow(paste(sentences, collapse = " "), repair.unmarked = FALSE, layout = "ignore")

  # A strong starter can still indicate a boundary after a day-first date.
  expect_identical(r$text, sentences)
  expect_identical(r$audit$choice[r$audit$rule == "S_MONTH"], c("keep", "keep", "keep", "split"))
})

test_that("a month form can end a sentence before a number", {
  # An out-of-range day and a number after a closing quote both favour a split.
  sentences <- c("His name was Jan.", "42 guests applauded.", "\u201cMy name is Jan.\u201d", "31 guests applauded.")
  r <- .sentenceTestReflow(paste(sentences, collapse = " "))

  expect_identical(r$text, sentences)
  .expectSentenceDecision(r, "S_MONTH", "split")
  expect_equal(sum(r$audit$rule == "S_MONTH"), 2L)
})
