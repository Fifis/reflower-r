test_that("the new petals are registered with their passes and presets", {
  rules <- allRules()
  row <- function(name) rules[rules$rule == name, , drop = FALSE]

  expect_identical(row("J_LIST_LINES")$pass, "layout")
  expect_identical(row("S_DOUBLE_SPACE")$pass, "sentences")
  expect_identical(row("S_ORTHOGRAPHIC")$policy, "aggressive")
  # The orthographic petal reports through other rules, so it has no audit label of its own.
  expect_identical(row("S_ORTHOGRAPHIC")$audit, "")
  expect_true(all(rules$default[rules$rule %in% c("J_LIST_LINES", "S_DOUBLE_SPACE", "S_ORTHOGRAPHIC")]))
})

# B2b: a lowercase list separated by newlines (Golden Rule 42).
test_that("each line of a short paragraph without terminal punctuation stays apart", {
  r <- reflow("features\ncontact manager\nevents, activities\n")
  lists <- r$audit[r$audit$rule == "J_LIST_LINES", , drop = FALSE]

  expect_identical(r$text, c("features", "contact manager", "events, activities"))
  # One layout decision per wrap, anchored to the last character of the earlier line.
  expect_identical(lists$id, c("1:8:layout", "2:15:layout"))
  expect_identical(lists$choice, c("split", "split"))
  expect_true(all(lists$ambiguous))
  expect_match(lists$evidence[1L], "3 physical lines", fixed = TRUE)

  # An override keeps two items together.
  kept <- reflow("features\ncontact manager\nevents, activities\n", overrides = c("1:8:layout" = "keep"))
  expect_identical(kept$text, c("features contact manager", "events, activities"))
})

test_that("terminal punctuation, long lines or an exclusion leave wrapped lines joined", {
  expect_identical(reflow(c("tulips", "red roses."), repair.unmarked = FALSE)$text, "tulips red roses.")
  long <- c("a list item with far too many words in it", "next item")
  expect_identical(reflow(long, repair.unmarked = FALSE)$text, paste(long, collapse = " "))
  expect_identical(reflow(c("tulips", "red roses"), exclude = "J_LIST_LINES")$text, "tulips red roses")
})

test_that("a list line is never fused with the next one as a split word", {
  x <- c("foot", "ball game")
  lexicon <- wordlist("football")

  # Outside a list, the recognised joined word would be repaired; inside it, each line is an item.
  expect_identical(reflow(x, dictionary = lexicon, exclude = "J_LIST_LINES")$text, "football game")
  r <- reflow(x, dictionary = lexicon)
  expect_identical(r$text, x)
  expect_false(any(r$audit$rule == "J_UNMARKED_WORD"))
})

# B3a: two spaces after terminal punctuation, as GNU fmt reads them.
test_that("the two-space convention is detected from the runs of spaces in the input", {
  typed <- .doubleSpaceConvention("One.  Two.  Three.")
  justified <- .doubleSpaceConvention("a  b  c. d")
  empty <- .doubleSpaceConvention(character())

  expect_true(typed$active)
  expect_identical(c(typed$after.punctuation, typed$runs), c(2L, 2L))
  expect_false(justified$active)
  expect_identical(c(justified$after.punctuation, justified$runs), c(0L, 2L))
  expect_false(empty$active)
})

test_that("two spaces end a sentence after an abbreviation in a two-space document", {
  r <- reflow("We saw the U.S.A.  Granada was next.  It was late.")
  row <- r$audit[r$audit$id == "1:17:sentence", , drop = FALSE]

  expect_identical(r$text, c("We saw the U.S.A.", "Granada was next.", "It was late."))
  expect_true(r$summary$double.space)
  expect_identical(row$rule, "S_DOUBLE_SPACE")
  expect_identical(row$choice, "split")
  # The abbreviation would have kept the text together, so the decision is flagged for review.
  expect_true(row$ambiguous)
  # The second boundary has no conflicting evidence.
  expect_false(r$audit$ambiguous[r$audit$rule == "S_DOUBLE_SPACE" & r$audit$id != "1:17:sentence"])
})

test_that("single spaces, justified spacing or an exclusion do not trigger the two-space rule", {
  joined <- c("We saw the U.S.A. Granada was next.", "It was late.")
  single <- reflow("We saw the U.S.A. Granada was next. It was late.")
  justified <- reflow("We saw the  U.S.A.  Granada  was next. It was late.")
  excluded <- reflow("We saw the U.S.A.  Granada was next.  It was late.", exclude = "S_DOUBLE_SPACE")

  expect_identical(single$text, joined)
  expect_false(single$summary$double.space)
  # Most runs of spaces in justified text follow ordinary words, so the convention is not assumed.
  expect_identical(justified$text, joined)
  expect_false(justified$summary$double.space)
  # The convention is still reported, but the petal no longer acts on it.
  expect_identical(excluded$text, joined)
  expect_true(excluded$summary$double.space)
})

# B6a: Punkt's orthographic heuristic.
test_that("the orthographic context records lowercase types and mid-sentence capitals", {
  context <- .orthographicContext(
    c("The rose bloomed. Rose was here, said Iris.", "\u201cRose,\u201d said the 5th rose."))

  expect_true(all(c("rose", "bloomed", "said", "the") %in% context$lower))
  # A suffix after digits is not a word, and capitals after terminal punctuation or opening quotes are not mid-sentence.
  expect_false("th" %in% context$lower)
  expect_identical(context$upper.mid, "iris")
  expect_true(.orthographicStarter("Rose", context))
  expect_false(.orthographicStarter("Iris", context))
  expect_false(.orthographicStarter("", context))
})

test_that("a capital seen in lowercase elsewhere is a likely sentence starter after an abbreviation", {
  x <- "The parcel left the U.S. Customs held it. Nobody had customs forms."
  learned <- reflow(x)
  excluded <- reflow(x, exclude = "S_ORTHOGRAPHIC")
  row <- learned$audit[learned$audit$id == "1:24:sentence", , drop = FALSE]

  expect_identical(learned$text, c("The parcel left the U.S.", "Customs held it.", "Nobody had customs forms."))
  expect_identical(row$rule, "S_DOTTED")
  expect_match(row$evidence, "petal=S_ORTHOGRAPHIC", fixed = TRUE)
  expect_identical(excluded$text, c("The parcel left the U.S. Customs held it.", "Nobody had customs forms."))
})

test_that("a mid-sentence capital or a preceding title blocks the learned starter", {
  # Customs also appears capitalised mid-sentence, so it may be a name.
  expect_identical(reflow("The parcel left the U.S. Customs held it. Nobody had customs forms or Customs stamps.")$text,
                   c("The parcel left the U.S. Customs held it.", "Nobody had customs forms or Customs stamps."))

  # A title introduces a name even when the name is also a common noun.
  r <- reflow("Dr. Rose arrived. The rose wilted.")
  expect_identical(r$text, c("Dr. Rose arrived.", "The rose wilted."))
  expect_identical(r$audit$choice[r$audit$rule == "S_TITLE"], "keep")
})
