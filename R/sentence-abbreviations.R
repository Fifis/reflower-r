# Protect the internal periods of entries such as Ph.D. and user-defined dotted abbreviations.
.insideKnownAbbreviation <- function(candidate, abbreviations) {
  if (!nzchar(candidate$word)) return(FALSE)
  # Join the candidate's left token to a recognised ending, including the abbreviation's final period.
  prefix <- paste0(tolower(candidate$word), ".")
  forms <- as.character(unlist(abbreviations, use.names = FALSE))
  matching <- forms[which(startsWith(forms, prefix))]
  suffixes <- substring(matching, nchar(prefix) + 1L)
  length(suffixes) > 0L && any(startsWith(tolower(candidate$tail.text), paste0(suffixes, ".")))
}

# Name the petal that splits after a month form, or return an empty name to keep the period inside the sentence.
.monthEndingPetal <- function(candidate, before.capital) {
  # A day is 1 to 31, with an optional leading zero or ordinal suffix. A four-digit year also suggests a date.
  day <- "(?:0?[1-9]|[12][0-9]|3[01])(?:st|nd|rd|th)?"
  # Match a whole token after ordinary spacing. Exclude units, decimals and thousands separators.
  date.right <- paste0("^\\h+(?:", day, "|[1-9][0-9]{3})(?![\\p{L}\\p{M}\\p{N}_]|[.,][0-9])")
  if (!candidate$closer && candidate$number &&
      grepl(date.right, candidate$tail.text, ignore.case = TRUE, perl = TRUE)) return("")

  # A familiar starter, a closing mark or a number outside the date pattern favours a boundary.
  if (candidate$starter || candidate$closer || candidate$number) return("S_MONTH")

  # A separate day token before the month keeps a phrase such as the 12 Sept. London edition together.
  # The look-behind excludes digits attached to a word, a longer number or a decimal point.
  if (!before.capital) return("")
  before.month <- substr(candidate$before, 1L, nchar(candidate$before) - nchar(candidate$word))
  date.left <- paste0("(?<![\\p{L}\\p{M}\\p{N}_.])", day, "\\h+$")
  if (grepl(date.left, before.month, ignore.case = TRUE, perl = TRUE)) "" else "S_MONTH_BEFORE_CAPITAL"
}

# Abbreviation classes can veto a split after a single period. The first matching class takes precedence.
.periodAbbreviation <- function(candidate, abbreviations, petals) {
  word <- candidate$word
  lower.word <- tolower(word)
  starter <- candidate$starter
  # Titles and references normally introduce names and identifiers. I and A may be initials after a title.
  # A starter learned from the document's orthography is ignored here: a name such as Rose is also a common noun.
  # A missing space can chain a title to the previous sentence, as in `Tuesday.Mr`, so also try the last segment.
  if (petals[["S_TITLE"]] &&
      (lower.word %in% abbreviations$title || sub("^.*\\.", "", lower.word) %in% abbreviations$title)) {
    title.starter <- starter && !isTRUE(candidate$ortho.starter)
    return(list(rule = "S_TITLE", keep = !title.starter || candidate$next.word %in% c("I", "A"), chk12 = TRUE))
  }
  if (petals[["S_REFERENCE"]] && lower.word %in% abbreviations$reference) {
    return(list(rule = "S_REFERENCE", keep = !starter, chk12 = TRUE))
  }
  # Only al., vs. and v. can split before a likely sentence starter.
  if (petals[["S_CONNECTIVE"]] && lower.word %in% abbreviations$connective) {
    return(list(rule = "S_CONNECTIVE", keep = !starter || !lower.word %in% c("al", "vs", "v"), chk12 = TRUE))
  }

  # Keep the taxonomic formula n. sp. across physical wraps. Its final period can still end a sentence.
  if (petals[["S_SCIENTIFIC_ABBREVIATION"]]) {
    formula.start <- lower.word == "n" && grepl("^sp\\.", candidate$after, ignore.case = TRUE, perl = TRUE)
    formula.continues <- lower.word == "sp" && candidate$lower &&
      grepl("(?<![\\p{L}\\p{M}\\p{N}])n\\.\\h+sp$", candidate$before, ignore.case = TRUE, perl = TRUE)
    if (formula.start || formula.continues) {
      return(list(rule = "S_SCIENTIFIC_ABBREVIATION", keep = TRUE, chk12 = TRUE))
    }
  }

  # Month spellings can also be names. Check the date context before applying the general flexible rule.
  flexible <- lower.word %in% abbreviations$flexible
  if (petals[["S_MONTH"]] && flexible && lower.word %in% .month.abbreviations &&
      (candidate$number || candidate$upper)) {
    petal <- .monthEndingPetal(candidate, petals[["S_MONTH_BEFORE_CAPITAL"]])
    return(list(rule = "S_MONTH", keep = !nzchar(petal), chk12 = TRUE,
                petal = if (petal == "S_MONTH_BEFORE_CAPITAL") petal))
  }

  # A degree after a verb of attainment can complete a clause. A following bare capital is weaker evidence.
  if (petals[["S_DEGREE_END"]] && flexible && candidate$upper && !starter && !candidate$closer &&
      lower.word %in% c("ph.d", "m.d")) {
    # Allow a determiner between the verb and the dotted degree at the end of the left context.
    attained <- paste0("(?i)\\b(?:earned|held|holds|received|obtained|completed|awarded)\\h+",
                       "(?:(?:an?|his|her|their)\\h+)?[\\p{L}.]+$")
    if (grepl(attained, candidate$before, perl = TRUE)) {
      return(list(rule = "S_DEGREE_END", keep = FALSE, chk12 = TRUE))
    }
  }

  # Dotted acronyms and initials may terminate a sentence, especially before common starters.
  initial <- petals[["S_INITIAL"]] && grepl("^\\p{Lu}$", word, perl = TRUE)
  dotted <- petals[["S_DOTTED"]] && grepl("^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)
  flexible <- petals[["S_ABBREVIATION"]] && flexible
  if (!flexible && !dotted && !initial) return(NULL)
  rule <- if (initial) "S_INITIAL" else if (dotted) "S_DOTTED" else "S_ABBREVIATION"
  list(rule = rule, keep = !starter && !(candidate$closer && candidate$upper), chk12 = flexible)
}
