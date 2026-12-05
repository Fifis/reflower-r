# Fix the abbreviation classes so changes to the default lists cannot affect these tests
auditAbbrevs <- function() {
  list(title = c("prof", "dr"), reference = "fig", connective = "etc", flexible = "jan")
}

# Reuse small fixtures without sharing mutable test results
auditText <- function() {
  c("I met Prof. John C.", "Nash. He was driving a Ford model T.", "That was unexpected.")
}

hyphenText <- function() {
  c("  International-", "isation works. Co-", "operate now. Well-", "known facts. First-", "and second-order.")
}

# Replace the dictionary loader with a deterministic, vectorised word lookup
mockDictionary <- function(lang, optional = FALSE) {
  function(words) {
    tolower(words) %in% c("internationalisation", "international", "cooperate", "co-operate", "co", "operate",
                         "well", "known", "first", "and", "govern", "government")
  }
}

test_that("reflow returns text, audit and summary with the expected sentence segmentation", {
  r <- reflow(auditText(), abbreviations = auditAbbrevs())

  # Check the public return contract and sentence output.
  expect_named(r, c("text", "audit", "summary", "paragraphs", "input", "wrap.profile"))
  expect_identical(r$text, c("I met Prof. John C. Nash.", "He was driving a Ford model T.", "That was unexpected."))

  # Summary counts include ambiguous sentence boundaries and the two physical layout hints.
  expect_equal(r$summary$paragraphs, 1L)
  expect_equal(r$summary$sentences, 3L)
  expect_equal(r$summary$ambiguous, 5L)
  expect_identical(r$audit$id[r$audit$kind == "layout"], c("1:19:layout", "2:36:layout"))
})

test_that("sentence decisions have stable source IDs, rule names and ambiguity flags", {
  r <- reflow(auditText(), abbreviations = auditAbbrevs())
  sentences <- r$audit[r$audit$kind == "sentence", , drop = FALSE]

  # Both accepted and rejected candidate boundaries must appear in the audit.
  expect_identical(sentences$id, c("1:11:sentence", "1:19:sentence", "2:5:sentence", "2:36:sentence", "3:20:sentence"))
  expect_identical(sentences$rule, c("S_TITLE", "S_INITIAL", "S_DEFAULT", "S_INITIAL", "S_PARAGRAPH_END"))
  expect_identical(sentences$choice, c("keep", "keep", "split", "split", "split"))
  expect_identical(sentences$ambiguous, c(TRUE, TRUE, FALSE, TRUE, FALSE))
})

test_that("layout and sentence breaks at the same position produce a single break", {
  r <- reflow(c("Go.", "Then left."), layout = "johnflux")
  expect_identical(r$text, c("Go.", "Then left."))
  expect_equal(r$summary$sentences, 2L)
})

test_that("an indentation cue can separate an unpunctuated heading in layout mode", {
  r <- reflow(c("CHAPTER ONE", "  The tale began."), repair.unmarked = FALSE, layout = "johnflux")

  expect_identical(r$text, c("CHAPTER ONE", "The tale began."))
  expect_identical(r$audit$choice[r$audit$rule == "J_JOHNFLUX"], "split")
})

test_that("quote grouping stops at the closing curly quote", {
  r <- reflow("He said, \u201cOne. Two.\u201d Then left.", group.quotes = TRUE)
  expect_identical(r$text, c("He said, \u201cOne. Two.\u201d", "Then left."))
  expect_equal(sum(r$audit$rule == "S_QUOTE_GROUP"), 1L)
})

test_that("filtering the audit preserves text and full-run summary counts", {
  x <- auditText()
  a <- auditAbbrevs()
  r <- reflow(x, abbreviations = a)
  filtered <- reflow(x, abbreviations = a, audit = "ambiguous")

  # Only the audit rows should change when filtering is enabled.
  expect_identical(filtered$text, r$text)
  expect_identical(filtered$summary, r$summary)
  expect_identical(filtered$audit$id, r$audit$id[r$audit$ambiguous])
})

test_that("audit coordinates refer to original physical lines and Unicode character positions", {
  # Include indentation, tabs, a blank line and an embedded newline.
  x <- c("  \u00c9lan\t  ends.  He goes.", "", "  Next paragraph.\nStill here.")
  r <- reflow(x, abbreviations = auditAbbrevs())

  expect_identical(r$text, c("\u00c9lan ends.", "He goes.", "", "Next paragraph.", "Still here."))
  expect_identical(r$audit$id, c("1:14:sentence", "1:24:sentence", "3:3:paragraph",
                                "3:17:layout", "3:17:sentence", "4:11:sentence"))
  expect_equal(r$summary$paragraphs, 2L)
  expect_equal(r$summary$sentences, 4L)
})

test_that("lowercase followers are rejected but still recorded in the audit", {
  r <- reflow("A word. another follows.", abbreviations = auditAbbrevs())

  expect_identical(r$text, "A word. another follows.")
  expect_equal(r$audit$rule[1L], "S_LOWERCASE")
  expect_equal(r$audit$choice[1L], "keep")
  expect_true(r$audit$ambiguous[1L])

  # Sentence-only processing must not load a dictionary.
  expect_false(r$summary$dictionary_loaded)
})

test_that("wrapped hyphens are dropped, retained or followed by a space as appropriate", {
  # Mock only the dictionary loader; testthat restores it after this test.
  local_mocked_bindings(.loadDictionary = mockDictionary, .package = "reflower")
  x <- hyphenText()
  r <- reflow(x, abbreviations = auditAbbrevs())
  h <- r$audit[r$audit$kind == "hyphen", , drop = FALSE]

  # Exercise a discretionary hyphen, ambiguous spelling, compound and suspended compound.
  expect_identical(r$text, c("Internationalisation works.", "Co-operate now.", "Well-known facts.",
                            "First- and second-order."))
  expect_identical(h$rule, c("H_JOIN_ONLY", "H_BOTH_VALID", "H_COMPOUND", "H_SUSPENDED"))
  expect_identical(h$choice, c("drop", "retain", "retain", "space"))
  expect_identical(h$ambiguous, rep(TRUE, 4L))
  expect_true(r$summary$dictionary_loaded)

  # The source columns include indentation and the original hyphen, even if removed.
  expect_identical(h$line, 1:4)
  expect_identical(h$column, as.integer(nchar(x[1:4])))
})

test_that("removing a hyphen does not shift subsequent sentence source coordinates", {
  local_mocked_bindings(.loadDictionary = mockDictionary, .package = "reflower")
  r <- reflow(hyphenText(), abbreviations = auditAbbrevs())

  # The period in 'isation works.' is character 14 of the second input line.
  expect_true("2:14:sentence" %in% r$audit$id)
})

test_that("ambiguity markers change only the returned text", {
  local_mocked_bindings(.loadDictionary = mockDictionary, .package = "reflower")
  x <- hyphenText()
  a <- auditAbbrevs()
  r <- reflow(x, abbreviations = a)
  marked <- reflow(x, abbreviations = a, mark = TRUE, marker = "[?]")

  # Rendering markers must not change source coordinates, evidence or decisions.
  expect_identical(marked$audit, r$audit)
  expect_identical(marked$summary, r$summary)
  expect_identical(marked$text, c("International[?]isation works.", "Co-[?]operate now.", "Well-[?]known facts.",
                                 "First-[?] and second-order."))
})

test_that("intact spellings in later paragraphs guide ambiguous hyphen repair", {
  local_mocked_bindings(.loadDictionary = mockDictionary, .package = "reflower")
  # A typographic hyphen in the later paragraph counts as an instance of the hyphenated spelling.
  x <- c("Co-", "operate.", "", "We cooperate and cooperate.", "We co\u2010operate.")
  likely <- reflow(x, repair.unmarked = FALSE, layout = "ignore")
  conservative <- reflow(x, repair.unmarked = FALSE, layout = "ignore", aggressive = FALSE)

  # Both spellings occur intact. Only the aggressive policy follows the more frequent joined form.
  expect_identical(likely$text[1L], "Cooperate.")
  expect_identical(conservative$text[1L], "Co-operate.")
  h <- likely$audit[likely$audit$kind == "hyphen", , drop = FALSE]
  expect_identical(h$rule, "H_BOTH_ATTESTED")
  expect_match(h$evidence, "intact counts=2/1", fixed = TRUE)
})

test_that("numeric ranges and prose dashes use different joins without loading a dictionary", {
  local_mocked_bindings(.loadDictionary = function(lang) stop("Unexpected dictionary load"), .package = "reflower")
  x <- c("Pages 12\u2013", "14.", "", "An aside\u2014", "continued.")
  r <- reflow(x, repair.unmarked = FALSE, layout = "ignore")
  h <- r$audit[r$audit$kind == "hyphen", , drop = FALSE]

  # The range keeps its dash without a space. The prose dash keeps the following space.
  expect_identical(r$text, c("Pages 12\u201314.", "", "An aside\u2014 continued."))
  expect_identical(h$rule, c("H_NUMBER_RANGE", "H_DASH"))
  expect_identical(h$id, c("1:9:hyphen", "4:9:hyphen"))
  expect_false(r$summary$dictionary_loaded)
})

test_that("conservative mode keeps the space at a recognised unmarked word split", {
  local_mocked_bindings(.loadDictionary = mockDictionary, .package = "reflower")
  x <- c("The govern", "ment responded.", "", "The government replied.")
  likely <- reflow(x)
  conservative <- reflow(x, aggressive = FALSE)

  # Both modes record the recognised spelling. Only the aggressive mode removes the space.
  expect_identical(likely$text[1L], "The government responded.")
  expect_identical(conservative$text[1L], "The govern ment responded.")
  wrap <- conservative$audit[conservative$audit$rule == "J_UNMARKED_WORD", , drop = FALSE]
  expect_identical(wrap$choice, "space")
  expect_match(wrap$evidence, "intact count=1", fixed = TRUE)
})

test_that("soft and non-breaking hyphens are handled without dictionary lookup", {
  # Fail explicitly if a Unicode hyphen triggers an unexpected dictionary load.
  local_mocked_bindings(.loadDictionary = function(lang) stop("Unexpected dictionary load"), .package = "reflower")
  r <- reflow(c("Co\u00ad", "operate. Well\u2011", "known."), abbreviations = auditAbbrevs())
  h <- r$audit[r$audit$kind == "hyphen", , drop = FALSE]

  # Drop a soft hyphen; retain and flag a non-breaking hyphen at a physical wrap.
  expect_identical(r$text, c("Cooperate.", "Well\u2011known."))
  expect_identical(h$rule, c("H_SOFT", "H_NONBREAKING"))
  expect_identical(h$ambiguous, c(FALSE, TRUE))
  expect_false(r$summary$dictionary_loaded)
})

test_that("orphan hyphens are preserved and marked without crossing paragraph boundaries", {
  local_mocked_bindings(.loadDictionary = function(lang) stop("Unexpected dictionary load"), .package = "reflower")
  r <- reflow(c("An orphan-", "", "Another paragraph."), abbreviations = auditAbbrevs(), mark = TRUE, marker = "[?]")

  expect_identical(r$text, c("An orphan-[?]", "", "Another paragraph."))
  expect_true("H_ORPHAN" %in% r$audit$rule)
  expect_false(r$summary$dictionary_loaded)
})

test_that("empty and whitespace-only inputs return an empty audit and zero counts", {
  # Exercise each representation of an empty document.
  for (x in list(character(), "", c(" ", "\t", ""))) {
    r <- reflow(x, abbreviations = auditAbbrevs())

    expect_named(r, c("text", "audit", "summary", "paragraphs", "input", "wrap.profile"))
    expect_identical(r$text, character())
    expect_s3_class(r$audit, "data.frame")
    expect_equal(nrow(r$audit), 0L)
    expect_equal(ncol(r$audit), 11L)
    expect_equal(r$summary$sentences, 0L)
    expect_equal(r$summary$paragraphs, 0L)
    expect_equal(r$summary$ambiguous, 0L)
  }
})
