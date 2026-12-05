# Load the English Golden Rules of Pragmatic Segmenter. Only files named test*.R run as tests, so this one is data.
source(test_path("golden-rules-en.R"), local = TRUE)

# Run one rule with the default rules. An empty word list keeps unmarked-split checks off the bundled dictionary.
goldenRun <- function(rule) reflow(rule$input, dictionary = wordlist(character()))$text

# Rules that reflow() currently segments exactly as expected. Add a rule here once reflow() handles it.
golden.passing <- c(1:9, 11, 13:17, 19:30, 34, 40:42, 46, 48, 49, 52)

test_that("the fixture holds all 52 English Golden Rules", {
  expect_length(golden.rules, 52L)
  expect_identical(vapply(golden.rules, `[[`, numeric(1), "id"), as.numeric(1:52))
})

test_that("every Golden Rule is reflowed without losing or inventing visible characters", {
  for (rule in golden.rules) {
    out <- goldenRun(rule)
    # Segmentation may move whitespace but must keep every other character in order, in one paragraph.
    expect_identical(gsub("[\\h\\v]+", "", paste(out, collapse = ""), perl = TRUE),
                     gsub("[\\h\\v]+", "", rule$input, perl = TRUE), info = rule$title)
    expect_false(any(out == ""), info = rule$title)
  }
})

test_that("the Golden Rules that reflow handles stay handled", {
  for (rule in golden.rules[golden.passing]) {
    expect_identical(goldenRun(rule), rule$expected, info = paste0(rule$id, ". ", rule$title))
  }
})
