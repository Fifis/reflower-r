test_that("the catalogue identifies defaults, prerequisites and required petals", {
  rules <- allRules()
  defaults <- setNames(rules$default, rules$rule)

  expect_equal(anyDuplicated(rules$rule), 0L)
  expect_true(all(rules$requires %in% c("", rules$rule)))
  expect_true(defaults[["P_BLANK"]])
  expect_false(defaults[["P_INDENT"]])
  expect_false(defaults[["S_QUOTE_GROUP"]])
  expect_false(defaults[["J_JOHNFLUX_SPLIT"]])
  expect_identical(rules$rule[rules$required], "S_PARAGRAPH_END")
})

test_that("an individual petal can override the aggressive preset", {
  x <- c("The azalea wilted.", "another bloomed.")
  # Include only the lowercase refinement in an otherwise conservative sentence pass.
  conservative <- reflow(x, aggressive = FALSE, layout = "ignore", repair.unmarked = FALSE)
  selected <- reflow(x, aggressive = FALSE, layout = "ignore", repair.unmarked = FALSE,
                     include = "S_LOWERCASE_AT_WRAP")
  excluded <- reflow(x, layout = "ignore", repair.unmarked = FALSE, exclude = "S_LOWERCASE_AT_WRAP")

  expect_identical(conservative$text, paste(x, collapse = " "))
  expect_identical(selected$text, x)
  expect_identical(excluded$text, conservative$text)
  expect_match(selected$audit$evidence[selected$audit$rule == "S_LOWERCASE"], "petal=S_LOWERCASE_AT_WRAP")
})

test_that("a disabled pass leaves the required paragraph endings in the audit", {
  x <- c("The roses bloomed. The gardener cheered.", "", "The weeds applauded.")
  r <- reflow(x, exclude = "sentences", layout = "ignore", repair.unmarked = FALSE)

  expect_identical(r$text, x)
  expect_identical(r$audit$rule[r$audit$kind == "sentence"], rep("S_PARAGRAPH_END", 2L))

  # With every optional pass off, text assembly and the final source anchor still work.
  assembled <- reflow(x, mark = TRUE, exclude = unique(allRules()$pass))
  expect_identical(assembled$text, paste(x[nzchar(x)], collapse = " "))
  expect_identical(assembled$audit$rule, "S_PARAGRAPH_END")
  expect_false(assembled$summary$dictionary_loaded)

  expect_error(reflow(x, exclude = "S_PARAGRAPH_END"), "Required petal")
  expect_error(reflow(x, include = "S_UNPLANTED"), "Unknown petal or pass")
})

test_that("explicit inclusion enables a prerequisite and exclusion takes precedence", {
  x <- c("The iris chapter", "  The plot thickened.")
  # The split refinement turns on layout inspection even with the ignore preset.
  enabled <- reflow(x, include = "J_JOHNFLUX_SPLIT", layout = "ignore", repair.unmarked = FALSE)
  disabled <- reflow(x, include = "J_JOHNFLUX_SPLIT", exclude = "J_JOHNFLUX", layout = "ignore",
                     repair.unmarked = FALSE)

  expect_identical(enabled$text, trimws(x))
  expect_identical(enabled$audit$choice[enabled$audit$rule == "J_JOHNFLUX"], "split")
  expect_identical(disabled$text, paste(trimws(x), collapse = " "))
  expect_false("J_JOHNFLUX" %in% disabled$audit$rule)
})

test_that("paragraph, hyphen and review petals govern their own passes", {
  x <- c("Daffodils bowed", "  tulips applauded.")
  r <- reflow(x, paragraphs = "indent", exclude = "P_INDENT_CASE", layout = "ignore", repair.unmarked = FALSE)
  expect_identical(r$text, c(x[1L], "", trimws(x[2L])))

  x <- c("Plots 3\u2013", "7 needed weeding.")
  r <- reflow(x, exclude = "hyphens", layout = "ignore", repair.unmarked = FALSE)
  expect_identical(r$text, paste(x, collapse = " "))
  expect_false(r$summary$dictionary_loaded)

  r <- reflow(c("A rose", ", apparently."), include = "M_REVIEW_MARKERS", layout = "ignore", repair.unmarked = FALSE)
  expect_identical(r$text, "A rose!CHECK!, apparently.")
})
