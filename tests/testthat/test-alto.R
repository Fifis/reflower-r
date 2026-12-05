# A17: ALTO hyphenation metadata, read by readAlto() and applied by the H_ALTO petal.
test_that("ALTO metadata settles visible and unmarked wraps", {
  alto <- function(x, word) structure(x, alto.hyphens = data.frame(line = 1L, subs.content = word))
  dropped <- reflow(alto(c("The sun-", "flower bowed."), "sunflower"))
  retained <- reflow(alto(c("The sun-", "flower bowed."), "sun-flower"))
  joined <- reflow(alto(c("The sun", "flower bowed."), "sunflower"))

  expect_identical(dropped$text, "The sunflower bowed.")
  row <- dropped$audit[dropped$audit$id == "1:8:hyphen", , drop = FALSE]
  expect_identical(c(row$rule, row$choice), c("H_ALTO", "drop"))
  expect_false(row$ambiguous)
  expect_identical(retained$text, "The sun-flower bowed.")
  expect_identical(joined$text, "The sunflower bowed.")
  expect_identical(joined$audit$rule[joined$audit$id == "1:7:join"], "H_ALTO")
})

test_that("unmatched or excluded ALTO metadata falls back to the other rules, and bad metadata is an error", {
  mismatch <- structure(c("The sun-", "flower bowed."), alto.hyphens = data.frame(line = 1L, subs.content = "sunbeam"))
  r <- reflow(mismatch, dictionary = wordlist("sunflower"))
  expect_identical(r$text, "The sunflower bowed.")
  expect_identical(r$audit$rule[r$audit$kind == "hyphen"], "H_JOIN_ONLY")

  ignored <- structure(c("The sun-", "flower bowed."), alto.hyphens = data.frame(line = 1L, subs.content = "sunflower"))
  expect_identical(reflow(ignored, dictionary = wordlist(character()), exclude = c("H_ALTO", "H_PATTERN"))$text,
                   "The sun-flower bowed.")
  expect_error(reflow(structure("Text.", alto.hyphens = "sunflower")), "alto.hyphens attribute must be a data frame")
})

test_that("readAlto reads lines, blocks and hyphenation metadata", {
  skip_if_not_installed("xml2")
  xml <- paste0('<alto xmlns="http://www.loc.gov/standards/alto/ns-v4#"><Layout><Page><PrintSpace>',
                '<TextBlock><TextLine><String CONTENT="The"/><SP/><String CONTENT="sun" SUBS_TYPE="HypPart1" ',
                'SUBS_CONTENT="sunflower"/><HYP CONTENT="\u00ac"/></TextLine><TextLine><String CONTENT="flower" ',
                'SUBS_TYPE="HypPart2" SUBS_CONTENT="sunflower"/><SP/><String CONTENT="bowed."/></TextLine></TextBlock>',
                '<TextBlock><TextLine><String CONTENT="Next"/><SP/><String CONTENT="block."/></TextLine></TextBlock>',
                '</PrintSpace></Page></Layout></alto>')
  lines <- readAlto(xml)

  # The OCR hyphen sign is written as a hyphen, and an empty line separates the text blocks.
  expect_identical(as.vector(lines), c("The sun-", "flower bowed.", "", "Next block."))
  expect_identical(attr(lines, "alto.hyphens"), data.frame(line = 1L, subs.content = "sunflower"))
  expect_identical(reflow(lines)$text, c("The sunflower bowed.", "", "Next block."))
  expect_error(readAlto(c("a", "b")), "x must be a single path")
})
