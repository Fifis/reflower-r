test_that("wordlist() recognises listed words, with optional case folding and unknown verdicts", {
  lexicon <- wordlist(c("Settle", "flower"))
  strict <- wordlist(c("Settle", "flower"), ignore.case = FALSE)
  tentative <- wordlist("flower", unknown = NA)

  expect_identical(lexicon(c("settle", "FLOWER", "nation")), c(TRUE, TRUE, FALSE))
  expect_identical(strict(c("settle", "Settle")), c(FALSE, TRUE))
  # Unlisted words are unknown rather than rejected.
  expect_identical(tentative(c("flower", "nation")), c(TRUE, NA))

  # Invalid arguments are rejected when the recogniser is built.
  expect_error(wordlist(NA_character_), "words must be a character vector")
  expect_error(wordlist("a", ignore.case = NA), "ignore.case must be TRUE or FALSE")
  expect_error(wordlist("a", unknown = TRUE), "unknown must be FALSE or NA")
})

test_that("a custom recogniser replaces the bundled dictionary and is reported in the summary", {
  # Fail if the bundled dictionary is loaded although a custom recogniser was supplied.
  local_mocked_bindings(.loadDictionary = function(lang, optional = FALSE) stop("Unexpected dictionary load"),
                        .package = "reflower")
  r <- reflow(c("A sun-", "flower ran."), dictionary = wordlist(c("sun", "flower", "sunflower")))

  expect_identical(r$text, "A sunflower ran.")
  expect_identical(r$summary$dictionary_language, "custom")
  expect_true(r$summary$dictionary_loaded)
})

test_that("unknown verdicts from a custom recogniser reach the hyphen rules", {
  r <- reflow(c("A sun-", "flower ran."), dictionary = wordlist("sunflower", unknown = NA))
  h <- r$audit[r$audit$kind == "hyphen", , drop = FALSE]

  # Only the joined form is known; unknown fragments still let the aggressive fragment rule drop the hyphen.
  expect_identical(r$text, "A sunflower ran.")
  expect_identical(h$rule, "H_JOIN_FRAGMENT")
  expect_match(h$evidence, "known(joined/hyphenated/left/right)=TRUE/NA/NA/NA", fixed = TRUE)
})

test_that("a custom recogniser is asked about each spelling once per call", {
  calls <- character()
  counting <- function(words) {
    calls <<- c(calls, words)
    words %in% c("sun", "flower", "sunflower")
  }
  # The same wrap occurs twice, so the second query is answered from the cache.
  reflow(c("A sun-", "flower ran. Another sun-", "flower ran."), dictionary = counting)

  expect_identical(sort(calls), sort(c("sunflower", "sun-flower", "sun", "flower")))
})

test_that("malformed recognisers and dictionary arguments are errors", {
  expect_error(reflow(c("A sun-", "flower ran."), dictionary = function(words) TRUE),
               "dictionary must return TRUE, FALSE or NA")
  expect_error(reflow(c("A sun-", "flower ran."), dictionary = function(words) rep("yes", length(words))),
               "dictionary must return TRUE, FALSE or NA")
  expect_error(reflow("Text.", dictionary = "UK"), "dictionary must be NULL or a function")
})

test_that("without any dictionary, wrap hyphens get unknown verdicts and a single warning", {
  # Simulate a missing hunspell package or missing dictionary files.
  local_mocked_bindings(.loadDictionary = function(lang, optional = FALSE) NULL, .package = "reflower")
  warnings <- character()
  r <- withCallingHandlers(
    reflow(c("A sun-", "flower and a moon-", "beam."), repair.unmarked = FALSE, exclude = "H_PATTERN"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  h <- r$audit[r$audit$kind == "hyphen", , drop = FALSE]

  # Inconclusive evidence keeps both hyphens. The warning appears once per call, not once per wrap.
  expect_identical(r$text, "A sun-flower and a moon-beam.")
  expect_identical(h$rule, c("H_UNKNOWN", "H_UNKNOWN"))
  expect_match(h$evidence[1L], "known(joined/hyphenated/left/right)=NA/NA/NA/NA", fixed = TRUE)
  expect_length(warnings, 1L)
  expect_match(warnings, "No dictionary is available")
  expect_false(r$summary$dictionary_loaded)
})

test_that("without any dictionary, an unmarked word split keeps its space silently", {
  local_mocked_bindings(.loadDictionary = function(lang, optional = FALSE) NULL, .package = "reflower")
  expect_no_warning(r <- reflow(c("They will set", "tle disputes.")))

  expect_identical(r$text, "They will set tle disputes.")
  expect_false(any(r$audit$rule == "J_UNMARKED_WORD"))
})

test_that("dictionary() validates its arguments before loading anything", {
  expect_error(dictionary("FR"), "lang must contain UK, GB, USA or EN")
  expect_error(dictionary(character()), "lang must contain UK, GB, USA or EN")
  expect_error(dictionary("UK", extra = NA_character_), "extra must be a character vector")
})

test_that("dictionary() combines bundled dictionaries with extra words", {
  skip_if_not_installed("hunspell")
  lexicon <- dictionary(c("UK", "USA"), extra = "Spectrofluorometric")

  # British and American spellings are both accepted; extra words match in either case.
  expect_identical(lexicon(c("colour", "color", "spectrofluorometric", "Spectrofluorometric", "qzxvbn")),
                   c(TRUE, TRUE, TRUE, TRUE, FALSE))
  r <- reflow(c("A colour-", "ful day."), dictionary = lexicon)
  expect_identical(r$summary$dictionary_language, "custom")
})
