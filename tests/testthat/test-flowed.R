test_that("the format=flowed petals are off unless flowed = TRUE", {
  rules <- allRules()
  flowed <- rules[rules$rule %in% c("P_SIGNATURE", "P_QUOTE_DEPTH", "P_FLOWED", "J_FLOWED"), , drop = FALSE]

  expect_identical(nrow(flowed), 4L)
  expect_true(all(flowed$policy == "flowed"))
  expect_false(any(flowed$default))
})

# B4a: flowed and fixed lines.
test_that("a fixed line ends its paragraph and a flowed line continues it", {
  x <- c("This paragraph is ", "flowed across lines.", "A fixed sentence.", "Another fixed sentence.")
  r <- reflow(x, flowed = TRUE)
  row <- r$audit[r$audit$id == "3:1:paragraph", , drop = FALSE]

  expect_identical(r$text, c("This paragraph is flowed across lines.", "", "A fixed sentence.", "",
                             "Another fixed sentence."))
  expect_identical(c(row$rule, row$choice), c("P_FLOWED", "split"))
  # The sender stated these boundaries, so they are not ambiguous.
  expect_false(row$ambiguous)
  expect_match(row$evidence, "previous line fixed", fixed = TRUE)

  # Read as plain text, the same lines form one paragraph; an override can also keep a fixed line's successor.
  expect_identical(reflow(x)$text, c("This paragraph is flowed across lines.", "A fixed sentence.",
                                     "Another fixed sentence."))
  kept <- reflow(x, flowed = TRUE, overrides = c("3:1:paragraph" = "keep"))
  expect_identical(kept$text, c("This paragraph is flowed across lines.", "A fixed sentence.", "",
                                "Another fixed sentence."))
})

test_that("soft breaks join exactly, without word repairs", {
  # A hyphen before a soft break was followed by a space in the original text.
  r <- reflow(c("A well- ", "known fact."), flowed = TRUE)
  expect_identical(r$text, "A well- known fact.")
  expect_false(any(r$audit$kind == "hyphen"))

  # An unmarked split that plain text would repair is joined as sent.
  x <- c("They will set ", "tle disputes.")
  expect_identical(reflow(x, dictionary = wordlist("settle"))$text, "They will settle disputes.")
  expect_identical(reflow(x, dictionary = wordlist("settle"), flowed = TRUE)$text, "They will set tle disputes.")
})

# B4b: quote depth.
test_that("quote depth separates paragraphs, which are re-quoted with their marks", {
  x <- c("> Quoted text that ", "> flows on.", ">> Deeper quote.", "Reply text.")
  r <- reflow(x, flowed = TRUE)

  expect_identical(r$text, c("> Quoted text that flows on.", "", ">> Deeper quote.", "", "Reply text."))
  expect_identical(r$audit$rule[r$audit$id == "3:4:paragraph"], "P_QUOTE_DEPTH")
  expect_match(r$audit$evidence[r$audit$id == "3:4:paragraph"], "quote depth previous=1, current=2", fixed = TRUE)
  expect_identical(r$audit$rule[r$audit$id == "4:1:paragraph"], "P_QUOTE_DEPTH")
  # Audit columns and the detailed input refer to the original lines.
  expect_identical(r$input, x)
})

test_that("a change of quote depth wins over a flowed line", {
  expect_identical(reflow(c("> Quoted and flowed ", "Unquoted reply."), flowed = TRUE)$text,
                   c("> Quoted and flowed", "", "Unquoted reply."))
})

# B4c: the signature separator.
test_that("the signature separator stays on a line of its own", {
  r <- reflow(c("Thanks for the note.", "-- ", "Rose Gardener", "Kew"), flowed = TRUE)

  expect_identical(r$text, c("Thanks for the note.", "", "-- ", "", "Rose Gardener", "", "Kew"))
  expect_identical(r$audit$rule[r$audit$id %in% c("2:1:paragraph", "3:1:paragraph")], c("P_SIGNATURE", "P_SIGNATURE"))
})

# B4d: space-stuffing and DelSp.
test_that("one space-stuffing space is removed and DelSp joins without a space", {
  expect_identical(reflow(c(" From here on ", "it flows."), flowed = TRUE)$text, "From here on it flows.")

  x <- c("Lorem ipsum dolor si ", "t amet.")
  r <- reflow(x, flowed = TRUE, delsp = TRUE)
  row <- r$audit[r$audit$id == "1:20:join", , drop = FALSE]
  expect_identical(r$text, "Lorem ipsum dolor sit amet.")
  expect_identical(c(row$rule, row$choice), c("J_FLOWED", "retain"))
  expect_false(row$ambiguous)
  expect_identical(reflow(x, flowed = TRUE)$text, "Lorem ipsum dolor si t amet.")
})

test_that("invalid format=flowed arguments are errors", {
  expect_error(reflow("Text.", flowed = NA), "flowed must be TRUE or FALSE")
  expect_error(reflow("Text.", delsp = NA), "delsp must be TRUE or FALSE")
  expect_error(reflow("Text.", delsp = TRUE), "delsp applies only to format=flowed text")
  expect_error(reflow("Text.", flowed = TRUE, prefix = "> "), "Use either prefix or flowed")
})
