warnText <- function() c("I met Prof. John C.", "Nash. He was driving a Ford model T.", "That was unexpected.")
warnAbbrevs <- function() list(title = c("prof", "dr"), reference = "fig", connective = "etc", flexible = "jan")

# A4: announce ambiguous decisions.
test_that("warn = TRUE announces ambiguous decisions once, with their most frequent rules", {
  # Five decisions are ambiguous: two initials, one title and two layout hints.
  expect_warning(r <- reflow(warnText(), abbreviations = warnAbbrevs(), warn = TRUE),
                 "reflow\\(\\) made 5 ambiguous decisions \\(.*S_INITIAL: 2")
  # The warning changes neither the text nor the audit.
  expect_identical(r, reflow(warnText(), abbreviations = warnAbbrevs()))

  expect_warning(reflow("Dr. Smith left.", warn = TRUE), "made 1 ambiguous decision \\(S_TITLE: 1\\)")
})

test_that("no warning is given by default or when nothing is ambiguous", {
  expect_no_warning(reflow("Dr. Smith left."))
  expect_no_warning(reflow("Plain text here.", warn = TRUE))
  expect_error(reflow("Plain text here.", warn = NA), "warn must be TRUE or FALSE")
})

# A5: profile the physical line widths.
test_that("wrapProfile measures interior lines, paragraph endings and line-end hyphens", {
  x <- c("    First paragraph is spread", "over two physical lines.", "", "The next one is hyphen-",
         "ated here. It ends here.")
  profile <- wrapProfile(x)

  expect_identical(c(profile$lines, profile$nonblank, profile$paragraphs, profile$interior.lines), c(5L, 4L, 2L, 2L))
  expect_identical(profile$paragraph.end.lines, c(2L, 5L))
  # Interior widths include indentation; the last line of each paragraph is excluded.
  expect_identical(profile$widths, c(29L, 23L))
  expect_equal(unname(profile$width.quantiles[c("0%", "50%", "100%")]), c(23, 23, 29))
  # Equally frequent widths are listed widest first.
  expect_identical(profile$modal.widths, data.frame(width = c(29L, 23L), count = c(1L, 1L)))
  expect_identical(profile$line.end.hyphens, 1L)
  expect_identical(profile$hyphen.lines, 4L)
})

test_that("wrapProfile expands line breaks, ignores trailing spaces and treats form feeds as blank", {
  profile <- wrapProfile("ab  \ncd\n\f\nef")

  expect_identical(profile$lines, 4L)
  expect_identical(profile$paragraph.end.lines, c(2L, 4L))
  expect_identical(profile$widths, 2L)
})

test_that("wrapProfile handles empty input and rejects missing values", {
  profile <- wrapProfile(character())

  expect_identical(c(profile$lines, profile$nonblank, profile$paragraphs), c(0L, 0L, 0L))
  expect_identical(profile$widths, integer())
  expect_true(all(is.na(profile$width.quantiles)))
  expect_equal(nrow(profile$modal.widths), 0L)
  expect_error(wrapProfile(NA_character_), "x must be character without NA")
})

test_that("the detailed reflow result includes the wrap profile of its input", {
  x <- c("    First paragraph is spread", "over two physical lines.")
  expect_identical(reflow(x, repair.unmarked = FALSE)$wrap.profile, wrapProfile(x))
})
