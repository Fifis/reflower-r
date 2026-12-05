# Liang's classic example patterns, which hyphenate hy-phen-ation, in the layout of a LibreOffice pattern file.
examplePatterns <- function() {
  c("UTF-8", "LEFTHYPHENMIN 2", "RIGHTHYPHENMIN 3", "% a comment", "hy3ph", "he2n", "hena4", "hen5at", "1na/n=n,1,1",
    "COMPOUNDLEFTHYPHENMIN 2")
}

# A16: punctuation after a wrap hyphen.
test_that("a wrap hyphen followed by punctuation is kept and attached", {
  x <- c("Checks were pre-", ", peri- and post-operative.")
  r <- reflow(x)

  expect_identical(r$text, "Checks were pre-, peri- and post-operative.")
  expect_identical(r$audit$rule[r$audit$id == "1:16:hyphen"], "H_BEFORE_PUNCT")
  expect_identical(r$audit$choice[r$audit$id == "1:16:hyphen"], "retain")
  # Without the petal, the fragments cannot be read as words and keep their separating space.
  expect_identical(reflow(x, exclude = "H_BEFORE_PUNCT")$text, "Checks were pre- , peri- and post-operative.")
})

# A10: hyphenation patterns.
test_that("pattern files are parsed and Liang's algorithm finds the allowed break points", {
  h <- .parseHyphenation(examplePatterns())

  # Keywords, comments and non-standard patterns are skipped; the minimum fragment lengths are read.
  expect_identical(sort(ls(h$patterns)), c("hen", "hena", "henat", "hyph"))
  expect_identical(h$patterns[["henat"]], c(0L, 0L, 0L, 5L, 0L, 0L))
  expect_identical(c(h$max.length, h$left.min, h$right.min), c(5L, 2L, 3L))
  expect_identical(.hyphenationPoints("Hyphenation", h), c(2L, 6L))
  expect_identical(.hyphenationPoints("a", h), integer())

  # A longer minimum after the break removes the second point.
  h$right.min <- 6L
  expect_identical(.hyphenationPoints("hyphenation", h), 2L)
})

test_that("an allowed pattern break is weak evidence for removing a wrap hyphen", {
  local_mocked_bindings(.loadHyphenation = function(lang) .parseHyphenation(examplePatterns()), .package = "reflower")
  none <- wordlist(character())
  allowed <- reflow(c("The hy-", "phenation test."), dictionary = none)
  excluded <- reflow(c("The hy-", "phenation test."), dictionary = none, exclude = "H_PATTERN")
  forbidden <- reflow(c("The hyph-", "enation test."), dictionary = none)

  # The dictionary knows none of the spellings, so only the patterns decide.
  expect_identical(allowed$text, "The hyphenation test.")
  expect_identical(allowed$audit$rule[allowed$audit$kind == "hyphen"], "H_PATTERN")
  expect_match(allowed$audit$evidence[allowed$audit$kind == "hyphen"], "pattern-break=TRUE", fixed = TRUE)
  expect_identical(excluded$text, "The hy-phenation test.")
  expect_identical(forbidden$text, "The hyph-enation test.")
  expect_match(forbidden$audit$evidence[forbidden$audit$kind == "hyphen"], "pattern-break=FALSE", fixed = TRUE)
})

test_that("missing pattern files leave the pattern evidence unknown", {
  local_mocked_bindings(.loadHyphenation = function(lang) NULL, .package = "reflower")
  r <- reflow(c("The hy-", "phenation test."), dictionary = wordlist(character()))

  expect_identical(r$text, "The hy-phenation test.")
  expect_match(r$audit$evidence[r$audit$kind == "hyphen"], "pattern-break=NA", fixed = TRUE)
})

# A11: listed hyphenated spellings versus Hunspell's productive compounds.
test_that("a hyphenated spelling accepted only through its parts becomes unknown", {
  # The recogniser accepts both hyphenated forms, as Hunspell would, but lists only co-operate.
  lexicon <- function(lang, optional = FALSE) {
    accepted <- c("inter", "national", "international", "inter-national", "co", "operate", "cooperate", "co-operate")
    recogniser <- function(words) tolower(words) %in% accepted
    attr(recogniser, "hyphenated") <- function(words) tolower(words) %in% "co-operate"
    recogniser
  }
  local_mocked_bindings(.loadDictionary = lexicon, .package = "reflower")
  unlisted <- reflow(c("The inter-", "national show."), repair.unmarked = FALSE)
  plain <- reflow(c("The inter-", "national show."), repair.unmarked = FALSE, exclude = "H_EXACT_ENTRY")
  listed <- reflow(c("We co-", "operate."), repair.unmarked = FALSE)

  # The unlisted form no longer counts as known, so the recognised joined word wins.
  expect_identical(unlisted$text, "The international show.")
  h <- unlisted$audit[unlisted$audit$kind == "hyphen", , drop = FALSE]
  expect_identical(h$rule, "H_JOIN_UNKNOWN_HYPHEN")
  expect_match(h$evidence, "hyphenated-entry=FALSE", fixed = TRUE)
  expect_identical(plain$text, "The inter-national show.")
  # A listed hyphenated spelling keeps its positive verdict.
  expect_identical(listed$text, "We co-operate.")
  expect_match(listed$audit$evidence[listed$audit$kind == "hyphen"], "hyphenated-entry=TRUE", fixed = TRUE)
})

test_that("dictionary() and custom recognisers keep or lack the listed-entry check", {
  custom <- .newReflowDictionary("en_GB", FALSE, wordlist("sun-flower"))
  expect_identical(custom$entry("sun-flower"), NA)
  expect_null(custom$dialect("sun"))

  skip_if_not_installed("hunspell")
  lexicon <- dictionary("UK", extra = "rose-bed")
  expect_true(attr(lexicon, "hyphenated")("rose-bed"))
  expect_false(attr(lexicon, "hyphenated")("inter-national"))
})

# A12: the other English dictionary.
test_that("the other dialect's verdicts are recorded and disagreement is flagged", {
  dialects <- function(lang, optional = FALSE) {
    accepted <- if (lang == "en_GB") c("colour", "ful", "colourful") else c("color", "ful", "colorful")
    function(words) tolower(words) %in% accepted
  }
  local_mocked_bindings(.loadDictionary = dialects, .package = "reflower")
  r <- reflow(c("A colour-", "ful day."), repair.unmarked = FALSE)
  excluded <- reflow(c("A colour-", "ful day."), repair.unmarked = FALSE, exclude = "H_DIALECTS")
  evidence <- r$audit$evidence[r$audit$kind == "hyphen"]

  expect_identical(r$text, "A colourful day.")
  expect_match(evidence, "other-dialect(en_US)=FALSE/FALSE/FALSE/TRUE", fixed = TRUE)
  expect_match(evidence, "dialects-disagree", fixed = TRUE)
  expect_no_match(excluded$audit$evidence[excluded$audit$kind == "hyphen"], "other-dialect", fixed = TRUE)
})
