test_that("hardWrap fills ragged lines greedily and records paragraph starts", {
  gold <- c("The rose took the chair. The iris raised a point of order.", "", "The daisy started afresh.")
  wrapped <- hardWrap(gold, width = 24)

  # The first line fits the width exactly; a word that would overflow moves to the next line.
  expect_identical(as.vector(wrapped), c("The rose took the chair.", "The iris raised a point", "of order.", "",
                                         "The daisy started", "afresh."))
  expect_identical(attr(wrapped, "paragraph.starts"), c(1L, 5L))
  expect_equal(nrow(attr(wrapped, "hyphens")), 0L)
})

test_that("reflow restores one-sentence-per-line gold text from its hard-wrapped form", {
  gold <- c("The rose took the chair.", "The iris raised a point of order.", "", "The daisy started afresh.")
  expect_identical(reflow(hardWrap(gold, width = 24), repair.unmarked = FALSE)$text, gold)
})

test_that("hardWrap adds a discretionary hyphen and records the complete word", {
  # Probability 1 makes the break certain. The remainder is too short to break again, so it overflows.
  wrapped <- hardWrap("Internationalisation matters", width = 10, hyphenate = 1)

  expect_identical(as.vector(wrapped), c("Internati-", "onalisation", "matters"))
  expect_identical(attr(wrapped, "hyphens"),
                   data.frame(line = 1L, column = 10L, word = "Internationalisation", type = "discretionary",
                              stringsAsFactors = FALSE))
})

test_that("hardWrap breaks a compound after its existing hyphen", {
  wrapped <- hardWrap("A well-known fact", width = 8, hyphenate = 1)

  expect_identical(as.vector(wrapped), c("A well-", "known", "fact"))
  h <- attr(wrapped, "hyphens")
  expect_identical(h$line, 1L)
  expect_identical(h$column, 7L)
  expect_identical(h$word, "well-known")
  expect_identical(h$type, "compound")
})

test_that("hardWrap moves or overflows a long word when hyphenation is off", {
  expect_identical(as.vector(hardWrap("tiny extraordinarily long", width = 6)), c("tiny", "extraordinarily", "long"))
})

test_that("hardWrap results are reproducible with a fixed seed", {
  gold <- "Characteristically unpredictable hyphenation demonstrates reproducibility admirably."
  set.seed(42)
  first <- hardWrap(gold, width = 15, hyphenate = 0.5)
  set.seed(42)
  second <- hardWrap(gold, width = 15, hyphenate = 0.5)
  expect_identical(first, second)
})

test_that("justified lines are padded from the left, except the last line of a paragraph", {
  expect_identical(as.vector(hardWrap("aa bb cc dd ee", width = 9, justify = "justified")), c("aa  bb cc", "dd ee"))
})

test_that("first-line and hanging indents count towards the width", {
  # Indentation alone marks the paragraphs when there are no blank lines.
  indented <- hardWrap(c("aa bb cc dd", "", "ee ff"), width = 8, paragraphs = "indent", indent = 2)
  expect_identical(as.vector(indented), c("  aa bb", "cc dd", "  ee ff"))
  expect_identical(attr(indented, "paragraph.starts"), c(1L, 3L))

  hanging <- hardWrap("aa bb cc dd", width = 8, hanging = 3)
  expect_identical(as.vector(hanging), c("aa bb cc", "   dd"))
})

test_that("a vector of widths is recycled over paragraphs", {
  expect_identical(as.vector(hardWrap(c("aa bb", "", "cc dd"), width = c(2, 5))), c("aa", "bb", "", "cc dd"))
})

test_that("page markers follow each full page and number the pages", {
  wrapped <- hardWrap(c("aa", "", "bb", "", "cc"), width = 5, page.length = 2, page.marker = "- %d -")

  # Blank separators occupy page lines; markers do not, and they leave the paragraph starts in place.
  expect_identical(as.vector(wrapped), c("aa", "", "- 1 -", "bb", "", "- 2 -", "cc"))
  expect_identical(attr(wrapped, "paragraph.starts"), c(1L, 4L, 7L))

  # The default marker is a form feed on a line of its own.
  expect_identical(as.vector(hardWrap("aa bb", width = 2, page.length = 1)), c("aa", "\f", "bb", "\f"))
})

test_that("hardWrap returns an empty result for empty input", {
  for (x in list(character(), c("", "  "))) {
    wrapped <- hardWrap(x)
    expect_identical(as.vector(wrapped), character())
    expect_identical(attr(wrapped, "paragraph.starts"), integer())
    expect_equal(nrow(attr(wrapped, "hyphens")), 0L)
  }
})

test_that("hardWrap rejects invalid arguments", {
  expect_error(hardWrap(NA_character_), "x must be character")
  expect_error(hardWrap("a", width = 4, indent = 4), "width must contain whole numbers")
  expect_error(hardWrap("a", width = 10.5), "width must contain whole numbers")
  expect_error(hardWrap("a", indent = 1.5), "indent and hanging must be non-negative")
  expect_error(hardWrap("a", hyphenate = 2), "hyphenate must be a probability")
  expect_error(hardWrap("a", page.length = -1), "page.length must be a non-negative")
  expect_error(hardWrap("a", page.marker = NA_character_), "page.marker must be a character vector")
  expect_error(hardWrap("a", justify = "centred"))
})
