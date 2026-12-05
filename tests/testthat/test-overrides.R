# Fixtures with known audit IDs (see test-reflow-audit.R): 2:36 is the split after "T." before "That", 1:19 is
# the layout hint after "C.", and 3:20 is the forced paragraph ending.
overrideText <- function() {
  c("I met Prof. John C.", "Nash. He was driving a Ford model T.", "That was unexpected.")
}
overrideAbbrevs <- function() {
  list(title = c("prof", "dr"), reference = "fig", connective = "etc", flexible = "jan")
}

test_that("a sentence override keeps a passage together and is labelled in the audit", {
  r <- reflow(overrideText(), abbreviations = overrideAbbrevs(), overrides = c("2:36:sentence" = "keep"))

  # The boundary after "T." disappears; the other decisions are unchanged.
  expect_identical(r$text, c("I met Prof. John C. Nash.", "He was driving a Ford model T. That was unexpected."))
  row <- r$audit[r$audit$id == "2:36:sentence", , drop = FALSE]
  expect_identical(row$rule, "OVERRIDE")
  expect_identical(row$choice, "keep")
  expect_identical(row$alternative, "split")
  expect_match(row$evidence, "^Override of S_INITIAL: split -> keep; ")
  expect_equal(as.integer(r$summary$by_rule[["OVERRIDE"]]), 1L)
})

test_that("an override that confirms the rule's choice changes only the audit label", {
  base <- reflow(overrideText(), abbreviations = overrideAbbrevs())
  r <- reflow(overrideText(), abbreviations = overrideAbbrevs(), overrides = c("2:36:sentence" = "split"))

  expect_identical(r$text, base$text)
  row <- r$audit[r$audit$id == "2:36:sentence", , drop = FALSE]
  expect_identical(row$rule, "OVERRIDE")
  expect_identical(row$alternative, "keep")
  expect_match(row$evidence, "split -> split", fixed = TRUE)
})

test_that("a layout override forces an output line break at a physical wrap", {
  r <- reflow(overrideText(), abbreviations = overrideAbbrevs(), overrides = c("1:19:layout" = "split"))

  expect_identical(r$text, c("I met Prof. John C.", "Nash.", "He was driving a Ford model T.", "That was unexpected."))
  row <- r$audit[r$audit$id == "1:19:layout", , drop = FALSE]
  expect_identical(row$rule, "OVERRIDE")
  expect_match(row$evidence, "^Override of J_JOHNFLUX: keep -> split; ")
})

test_that("a paragraph override merges indented paragraphs and renumbers them", {
  x <- c("The roses nodded off.", "    A new bed woke.")
  base <- reflow(x, paragraphs = "indent")
  r <- reflow(x, paragraphs = "indent", overrides = c("2:5:paragraph" = "keep"))

  # Without the override, the indented line starts a second paragraph.
  expect_equal(base$summary$paragraphs, 2L)
  expect_identical(base$text, c("The roses nodded off.", "", "A new bed woke."))

  # With it, the two lines form one paragraph, and the kept decision belongs to that paragraph.
  expect_equal(r$summary$paragraphs, 1L)
  expect_identical(r$text, c("The roses nodded off.", "A new bed woke."))
  row <- r$audit[r$audit$id == "2:5:paragraph", , drop = FALSE]
  expect_identical(row$rule, "OVERRIDE")
  expect_identical(row$choice, "keep")
  expect_identical(row$paragraph, 1L)
  expect_match(row$evidence, "^Override of P_INDENT: split -> keep; ")
})

test_that("hyphen overrides drop, retain or space a wrap hyphen", {
  x <- c("A sun-", "flower ran.")
  lexicon <- wordlist(c("sun", "flower", "sunflower"))
  base <- reflow(x, dictionary = lexicon)
  retained <- reflow(x, dictionary = lexicon, overrides = c("1:6:hyphen" = "retain"))
  spaced <- reflow(x, dictionary = lexicon, overrides = c("1:6:hyphen" = "space"))

  # The word list knows only the joined spelling, so the rule drops the hyphen.
  expect_identical(base$text, "A sunflower ran.")
  expect_identical(base$audit$rule[base$audit$id == "1:6:hyphen"], "H_JOIN_ONLY")
  expect_identical(retained$text, "A sun-flower ran.")
  expect_identical(spaced$text, "A sun- flower ran.")
  row <- retained$audit[retained$audit$id == "1:6:hyphen", , drop = FALSE]
  expect_identical(row$alternative, "drop | space")
  expect_match(row$evidence, "^Override of H_JOIN_ONLY: drop -> retain; ")
})

test_that("a join override restores the space at an unmarked word split", {
  x <- c("They will set", "tle disputes.")
  lexicon <- wordlist("settle")
  base <- reflow(x, dictionary = lexicon)
  r <- reflow(x, dictionary = lexicon, overrides = c("1:13:join" = "space"))

  expect_identical(base$text, "They will settle disputes.")
  expect_identical(r$text, "They will set tle disputes.")
  expect_identical(r$audit$rule[r$audit$id == "1:13:join"], "OVERRIDE")
})

test_that("IDs from the plain return form can be used as overrides", {
  plain <- reflow(overrideText(), abbreviations = overrideAbbrevs(), details = FALSE)
  log <- audit(plain)
  id <- log$id[log$rule == "S_INITIAL" & grepl("next=That", log$evidence, fixed = TRUE)]
  revised <- reflow(overrideText(), abbreviations = overrideAbbrevs(), overrides = setNames("keep", id),
                    details = FALSE)

  expect_identical(id, "2:36:sentence")
  expect_identical(as.vector(revised),
                   c("I met Prof. John C. Nash.", "He was driving a Ford model T. That was unexpected."))
})

test_that("malformed, invalid or obsolete overrides are errors", {
  x <- overrideText()
  a <- overrideAbbrevs()

  # Shape errors are found before any decision is made.
  expect_error(reflow(x, abbreviations = a, overrides = "keep"), "named character vector")
  expect_error(reflow(x, abbreviations = a, overrides = c("2:36:sentence" = NA_character_)), "named character vector")
  expect_error(reflow(x, abbreviations = a, overrides = c("2:36:sentence" = "keep", "2:36:sentence" = "split")),
               "Duplicated override IDs")
  expect_error(reflow(x, abbreviations = a, overrides = c("sentence 2" = "keep")), "Malformed override IDs")
  expect_error(reflow(x, abbreviations = a, overrides = c("2:36:word" = "keep")), "Unknown decision kind")
  expect_error(reflow(x, abbreviations = a, overrides = c("2:36:sentence" = "drop")), "Invalid override choices")

  # Rule-specific restrictions are found when the decision is made.
  expect_error(reflow(x, abbreviations = a, overrides = c("3:20:sentence" = "keep")),
               "not allowed for rule S_PARAGRAPH_END")
  expect_error(reflow(c("One part.", "", "Two parts."), overrides = c("3:1:paragraph" = "keep")),
               "not allowed for rule P_BLANK")
  expect_error(reflow(c("An orphan-", "", "Another paragraph."), overrides = c("1:10:hyphen" = "drop")),
               "not allowed for rule H_ORPHAN")

  # An ID that names no decision in this run is reported after the run.
  expect_error(reflow(x, abbreviations = a, overrides = c("9:9:sentence" = "keep")), "Unknown or obsolete override IDs")
})

test_that("the detailed result holds reconstructed paragraphs and the physical input", {
  x <- c("First line", "continues here.", "", "Second para.\nNew line.")
  r <- reflow(x, repair.unmarked = FALSE)

  expect_identical(r$paragraphs, c("First line continues here.", "Second para. New line."))
  # Embedded line breaks are expanded, so audit line numbers index this vector.
  expect_identical(r$input, c("First line", "continues here.", "", "Second para.", "New line."))
})

test_that("the plain result carries its audit, and audit() reads both forms", {
  x <- overrideText()
  a <- overrideAbbrevs()
  full <- reflow(x, abbreviations = a)
  plain <- reflow(x, abbreviations = a, details = FALSE)

  expect_type(plain, "character")
  expect_identical(as.vector(plain), full$text)
  expect_identical(attr(plain, "audit"), full$audit)
  expect_identical(audit(plain), full$audit)
  expect_identical(audit(full), full$audit)

  # Anything without an audit is rejected, and the switch must be a single logical value.
  expect_error(audit("plain text"), "does not contain a reflow audit")
  expect_error(audit(list(text = "a")), "does not contain a reflow audit")
  expect_error(reflow(x, details = NA), "details must be TRUE or FALSE")
})
