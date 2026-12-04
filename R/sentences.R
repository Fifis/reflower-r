# A small set of common opening words helps decide whether a period can end a sentence.
.sentence.starters <- c("I", "He", "She", "It", "We", "They", "You", "The", "This", "That", "These", "Those",
                        "There", "Here", "Then", "However", "Nevertheless", "But", "And", "Moreover", "Therefore",
                        "Thus", "Meanwhile", "Although", "When", "After", "Before", "If", "For", "In", "On", "At",
                        "As", "A", "An", "What", "Who", "Why", "How", "Next", "Instead", "Finally")

# Read the tokens and punctuation around a candidate for use in both the decision and the audit.
.sentenceContext <- function(text, pos, end) {
  # On the right, discard horizontal whitespace and opening quotes or brackets. On the left, capture the
  # last token, allowing dots between runs of Unicode letters, marks or numbers so U.S. is read as one unit.
  before <- substr(text, 1L, pos - 1L)
  after <- sub("^[\\h\u201c\u2018\"'(\\[\\{]+", "", substring(text, end + 1L), perl = TRUE)
  punct <- sub("[^.!?].*$", "", substring(text, pos, end))
  word <- regmatches(before, regexpr("[\\p{L}\\p{M}\\p{N}]+(?:\\.[\\p{L}\\p{M}\\p{N}]+)*$", before, perl = TRUE))
  if (!length(word)) word <- ""
  next.word <- sub("[^\\p{L}\\p{N}].*$", "", after, perl = TRUE)

  list(word = word, next.word = next.word, punct = punct, starter = next.word %in% .sentence.starters,
       upper = grepl("^\\p{Lu}", after, perl = TRUE), lower = grepl("^\\p{Ll}", after, perl = TRUE),
       number = grepl("^\\p{N}", after, perl = TRUE), closer = end > pos + nchar(punct) - 1L,
       preceding = if (nzchar(before)) substr(before, nchar(before), nchar(before)) else "")
}

# Abbreviation classes can veto a split after a single period. The first matching class takes precedence.
.periodAbbreviation <- function(candidate, abbreviations) {
  word <- candidate$word
  lower.word <- tolower(word)
  starter <- candidate$starter

  # Titles and references normally introduce names and identifiers. I and A may be initials after a title.
  if (lower.word %in% abbreviations$title) {
    return(list(rule = "S_TITLE", keep = !starter || candidate$next.word %in% c("I", "A"), chk12 = TRUE))
  }
  if (lower.word %in% abbreviations$reference) return(list(rule = "S_REFERENCE", keep = !starter, chk12 = TRUE))

  # Only al., vs. and v. can split before a likely sentence starter.
  if (lower.word %in% abbreviations$connective) {
    return(list(rule = "S_CONNECTIVE", keep = !starter || !lower.word %in% c("al", "vs", "v"), chk12 = TRUE))
  }

  # Dotted acronyms have one letter before each internal period and one at the end. An isolated capital
  # is an initial. These forms and flexible abbreviations can split after a closer before a capital.
  flexible <- lower.word %in% abbreviations$flexible
  dotted <- grepl("^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)
  initial <- grepl("^\\p{Lu}$", word, perl = TRUE)
  if (!flexible && !dotted && !initial) return(NULL)

  rule <- if (initial) "S_INITIAL" else if (dotted) "S_DOTTED" else "S_ABBREVIATION"
  list(rule = rule, keep = !starter && !(candidate$closer && candidate$upper), chk12 = flexible)
}

# Other single-period rules describe ambiguity without changing the boundary choice.
.periodReviewRule <- function(candidate, capital.end) {
  word <- candidate$word
  if (capital.end) return("S_CAPITAL_END")
  if (grepl("^\\p{N}+(?:\\.\\p{N}+)*$", word, perl = TRUE)) return("S_NUMBER_OR_LIST")
  if (candidate$number) return("S_NEXT_NUMBER")
  if (candidate$closer) return("S_CLOSING_MARK")
  if (candidate$upper && nzchar(word) && nchar(word) <= 3L) return("S_SHORT_WORD")
  NULL
}

# Apply punctuation and abbreviation rules, then the optional quotation grouping rule.
.sentenceDecision <- function(candidate, abbreviations, inside.quote) {
  # Start from the capital-or-number rule. An abbreviation can veto a split and the review-only rules
  # can flag a boundary while leaving its action unchanged.
  can.start <- candidate$upper || candidate$number
  capital.end <- grepl("\\p{Lu}{2}$", candidate$word, perl = TRUE)
  single.period <- candidate$punct == "."
  split <- can.start
  ambiguous <- !can.start
  chk12 <- FALSE

  if (single.period) {
    abbreviation <- .periodAbbreviation(candidate, abbreviations)
    if (is.null(abbreviation)) {
      rule <- .periodReviewRule(candidate, capital.end)
      ambiguous <- ambiguous || !is.null(rule)
      if (is.null(rule)) {
        rule <- if (can.start) "S_DEFAULT" else if (candidate$lower) "S_LOWERCASE" else "S_NEXT_NOT_CAPITAL"
      }
    } else {
      rule <- abbreviation$rule
      split <- can.start && !abbreviation$keep
      ambiguous <- TRUE
      chk12 <- abbreviation$chk12
    }

    # A period before lowercase text may be non-terminal.
    chk12 <- chk12 || (candidate$lower && !grepl("[\\p{Lu}@.]", candidate$preceding, perl = TRUE))
  } else if (grepl("^\\.{2,}$", candidate$punct)) {
    rule <- "S_ELLIPSIS"
    ambiguous <- TRUE
  } else {
    rule <- "S_EXCLAMATION_QUESTION"
    ambiguous <- ambiguous || candidate$closer || candidate$number
  }
  # Uppercase endings merit review independently of the boundary choice. Curly quote grouping is the
  # final sentence rule and can keep a candidate that the punctuation and abbreviation rules would split.
  chk13 <- capital.end || (!single.period && grepl("\\p{Lu}$", candidate$word, perl = TRUE))

  review <- inside.quote && split
  if (review) {
    rule <- "S_QUOTE_GROUP"
    split <- FALSE
  }
  flags <- c(if (chk12) "CHK12-like", if (chk13) "CHK13-like", if (review) "inside-curly-quote")
  list(rule = rule, split = split, ambiguous = ambiguous || length(flags) > 0L, flags = flags, review = review)
}

.reflowSentences <- function(text, map.line, map.column, layout.ends, abbreviations, group.quotes, record) {
  # A candidate starts with a run of full stops, question marks or exclamation marks and includes any
  # adjacent closing brackets or quotes. The look-ahead requires horizontal whitespace without consuming it.
  # Keep candidate discovery separate from the rules so later checks can also inspect internal token punctuation.
  size <- nchar(text)
  ending.pattern <- "[.!?]+[\\)\\]\\}\u201d\u2019\"']*"
  positions <- gregexpr(paste0(ending.pattern, "(?=\\h+)"), text, perl = TRUE)[[1L]]
  ends <- positions + attr(positions, "match.length") - 1L
  matched <- positions > 0L
  positions <- positions[matched]
  ends <- ends[matched]

  # The most recent curly quote tells us whether an ending, including attached closers, lies inside speech.
  inside.quote <- rep(FALSE, length(positions))
  if (group.quotes && length(positions)) {
    quotes <- gregexpr("[\u201c\u201d]", text, perl = TRUE)[[1L]]
    if (quotes[1L] > 0L) {
      quote.index <- findInterval(ends, quotes)
      inside.quote <- c(FALSE, substring(text, quotes, quotes) == "\u201c")[quote.index + 1L]
    }
  }

  # Record every decision against its original punctuation, including candidates we choose to keep together.
  splits <- reviews <- logical(length(positions))
  for (i in seq_along(positions)) {
    pos <- positions[i]
    end <- ends[i]
    candidate <- .sentenceContext(text, pos, end)
    decision <- .sentenceDecision(candidate, abbreviations, inside.quote[i])
    splits[i] <- decision$split
    reviews[i] <- decision$review
    evidence <- paste(c(paste0("prev=", candidate$word), paste0("next=", candidate$next.word),
                        paste0("punct=", candidate$punct), paste0("starter=", candidate$starter),
                        paste0("capital=", candidate$upper), paste0("number=", candidate$number),
                        paste0("closer=", candidate$closer), decision$flags), collapse = "; ")
    context <- substr(text, max(1L, pos - 70L), min(size, end + 70L))
    choice <- if (decision$split) "split" else "keep"
    alternative <- if (decision$split) "keep" else "split"
    record(map.line[pos], map.column[pos], "sentence", decision$rule, choice, alternative, decision$ambiguous,
           evidence, context)
  }

  # Always close the paragraph. Anchor to its terminal punctuation, or to the last character if there is none.
  end.pos <- regexpr(paste0(ending.pattern, "$"), text, perl = TRUE)[1L]
  terminal <- end.pos > 0L
  if (!terminal) end.pos <- size
  record(map.line[end.pos], map.column[end.pos], "sentence", "S_PARAGRAPH_END", "split", "", FALSE,
         paste0("Forced paragraph ending; terminal punctuation=", terminal), substr(text, max(1L, size - 99L), size))

  # Layout and sentence decisions may identify the same position. Keep a single ordered list of output ends.
  list(ends = sort(unique(c(layout.ends, ends[splits], size))), review.positions = ends[reviews])
}
