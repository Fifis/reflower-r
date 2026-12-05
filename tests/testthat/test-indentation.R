test_that("the indentation and prefix petals are registered with their presets", {
  rules <- allRules()
  row <- function(name) rules[rules$rule == name, , drop = FALSE]

  expect_true(row("P_INDENT_CHANGE")$default)
  expect_identical(row("P_HANGING")$policy, "indent or both paragraphs")
  expect_false(row("P_HANGING")$default)
  expect_identical(row("P_PREFIX")$policy, "prefix")
  expect_false(row("P_PREFIX")$default)
})

# B3b: a change of indentation after a paragraph's second line.
test_that("a later change of indentation starts a new paragraph", {
  x <- c("The roses spoke at length", "about the weather and the bees.", "    The tulips quoted a poem",
         "    about spring.")
  r <- reflow(x, repair.unmarked = FALSE)
  row <- r$audit[r$audit$id == "3:5:paragraph", , drop = FALSE]

  expect_identical(r$text, c("The roses spoke at length about the weather and the bees.", "",
                             "The tulips quoted a poem about spring."))
  expect_identical(c(row$rule, row$choice), c("P_INDENT_CHANGE", "split"))
  expect_true(row$ambiguous)

  # Excluding the petal, or overriding its decision, keeps one paragraph.
  joined <- c("The roses spoke at length about the weather and the bees.", "The tulips quoted a poem about spring.")
  expect_identical(reflow(x, repair.unmarked = FALSE, exclude = "P_INDENT_CHANGE")$text, joined)
  expect_identical(reflow(x, repair.unmarked = FALSE, overrides = c("3:5:paragraph" = "keep"))$text, joined)
})

test_that("the first line may differ, and small changes are ignored", {
  # First-line indent and hanging indent both keep a consistent body from the second line on.
  expect_identical(reflow(c("    The roses spoke at length", "about the weather.", "The bees agreed."),
                          repair.unmarked = FALSE)$text,
                   c("The roses spoke at length about the weather.", "The bees agreed."))
  expect_identical(reflow(c("Rose: a flower with", "    thorns and scent,", "    and a long history."),
                          repair.unmarked = FALSE)$text,
                   "Rose: a flower with thorns and scent, and a long history.")
  # A change of one column is below the two-column threshold.
  expect_identical(reflow(c("Line one is here", "and continues", " slightly offset."), repair.unmarked = FALSE)$text,
                   "Line one is here and continues slightly offset.")
})

# B3c: hanging indents.
test_that("hanging-indent documents are recognised from their indentation runs", {
  expect_true(.hangingIndent(c(FALSE, TRUE, TRUE, FALSE, TRUE)))
  # A document that starts indented, has one indented run, or has long baseline runs is not hanging.
  expect_false(.hangingIndent(c(TRUE, FALSE, FALSE, TRUE, FALSE)))
  expect_false(.hangingIndent(c(FALSE, TRUE)))
  expect_false(.hangingIndent(c(FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)))
})

test_that("in a hanging-indent document, each line at the baseline starts a paragraph", {
  x <- c("Rose, a flower with", "    thorns and scent.", "Tulip, a flower with", "    cups and bulbs.",
         "    It blooms early.")
  r <- reflow(x, paragraphs = "indent", repair.unmarked = FALSE)
  row <- r$audit[r$audit$id == "3:1:paragraph", , drop = FALSE]

  expect_identical(r$text, c("Rose, a flower with thorns and scent.", "", "Tulip, a flower with cups and bulbs.",
                             "It blooms early."))
  expect_identical(c(row$rule, row$choice), c("P_HANGING", "split"))
  expect_match(row$evidence, "hanging-indent layout", fixed = TRUE)

  # Without the petal, the indented capital line starts a paragraph of its own.
  excluded <- reflow(x, paragraphs = "indent", repair.unmarked = FALSE, exclude = "P_HANGING")
  expect_identical(excluded$text, c("Rose, a flower with thorns and scent.", "", "Tulip, a flower with cups and bulbs.",
                                    "", "It blooms early."))
})

# B3d: quotation and comment prefixes.
test_that("a prefix is stripped, separates paragraphs and is restored on output lines", {
  x <- c("> This is quoted", "> text. It ends.", ">", "> Second quote.", "My reply", "follows here.")
  r <- reflow(x, prefix = "> ", repair.unmarked = FALSE)
  row <- r$audit[r$audit$id == "5:1:paragraph", , drop = FALSE]

  # A bare > is an empty quoted line, so it separates the two quoted paragraphs.
  expect_identical(r$text, c("> This is quoted text.", "> It ends.", "", "> Second quote.", "",
                             "My reply follows here."))
  expect_identical(c(row$rule, row$choice), c("P_PREFIX", "split"))
  expect_match(row$evidence, "prefixed previous=TRUE; prefixed current=FALSE", fixed = TRUE)
  # Audit columns and the detailed input refer to the original lines, prefix included.
  expect_true("2:7:sentence" %in% r$audit$id)
  expect_identical(r$input, x)
})

test_that("a prefix may follow leading whitespace and its petal can be excluded", {
  expect_identical(reflow(c("  # Comment that", "  # continues."), prefix = "# ")$text, "# Comment that continues.")

  x <- c("> Quoted line", "> continues.", "Reply starts", "here.")
  expect_identical(reflow(x, prefix = "> ", repair.unmarked = FALSE)$text,
                   c("> Quoted line continues.", "", "Reply starts here."))
  # With neither the prefix nor the indentation rule, both parts join and take the first line's prefix.
  merged <- reflow(x, prefix = "> ", repair.unmarked = FALSE, exclude = c("P_PREFIX", "P_INDENT_CHANGE"))
  expect_identical(merged$text, c("> Quoted line continues.", "> Reply starts here."))

  expect_error(reflow(x, prefix = ""), "prefix must be NULL or a nonempty")
  expect_error(reflow(x, prefix = c(">", "#")), "prefix must be NULL or a nonempty")
})
