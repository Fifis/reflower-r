# A small set of common opening words helps decide whether a period can end a sentence.
.sentence.starters <- c("I", "He", "She", "It", "We", "They", "You", "The", "This", "That", "These", "Those",
                        "There", "Here", "Then", "However", "Nevertheless", "But", "And", "Moreover",
                        "Therefore", "Thus", "Meanwhile", "Although", "When", "After", "Before", "If", "For",
                        "In", "On", "At", "As", "A", "An", "What", "Who", "Why", "How", "Next", "Instead", "Finally")

# Find approximate URL and email spans once per paragraph, rather than once per punctuation mark.
.sentenceProtected <- function(text) {
  # Include URL paths and queries; email domains must contain at least one dot.
  pattern <- paste0("(?i)(?:\\b(?:https?://|ftp://|www\\.)[^\\h\\v<>\"'\u201c\u201d\u2018\u2019]+|",
                    "[\\p{L}\\p{N}._%+-]+@[\\p{L}\\p{N}-]+(?:\\.[\\p{L}\\p{N}-]+)+)")
  at <- gregexpr(pattern, text, perl = TRUE)[[1L]]
  if (at[1L] < 0L) return(list(starts = integer(), ends = integer()))
  tokens <- regmatches(text, list(at))[[1L]]
  # Trailing punctuation and closers are not protected, so a sentence may end after a URL.
  tokens <- sub("[.!?\u2026,;:)\\]\\}]+$", "", tokens, perl = TRUE)
  list(starts = as.integer(at), ends = as.integer(at + nchar(tokens) - 1L))
}

# Read the tokens and punctuation around a candidate for use in both the decision and the audit.
.sentenceContext <- function(text, pos, end, map.line, protected) {
  before <- substr(text, 1L, pos - 1L)
  tail.text <- substring(text, end + 1L)
  # Measure the actual gap before skipping opening quotes or brackets.
  gap <- nchar(tail.text) - nchar(sub("^\\h+", "", tail.text, perl = TRUE))
  after <- sub("^[\\h\u201c\u2018\"'(\\[\\{]+", "", tail.text, perl = TRUE)
  punct <- sub("[^.!?\u2026].*$", "", substring(text, pos, end))
  word <- regmatches(before, regexpr("[\\p{L}\\p{M}\\p{N}]+(?:\\.[\\p{L}\\p{M}\\p{N}]+)*$", before, perl = TRUE))
  if (!length(word)) word <- ""
  next.word <- sub("[^\\p{L}\\p{M}\\p{N}].*$", "", after, perl = TRUE)
  # The first meaningful character on the right may have come from another physical line.
  next.pos <- end + nchar(tail.text) - nchar(after) + 1L
  new.physical <- next.pos <= length(map.line) && !is.na(map.line[next.pos]) &&
    !is.na(map.line[pos]) && map.line[next.pos] != map.line[pos]
  # A candidate is protected only when its whole punctuation run is inside a URL/email span.
  in.token <- any(pos >= protected$starts & pos + nchar(punct) - 1L <= protected$ends)
  list(word = word, next.word = next.word, punct = punct, starter = next.word %in% .sentence.starters,
       upper = grepl("^\\p{Lu}", after, perl = TRUE), lower = grepl("^\\p{Ll}", after, perl = TRUE),
       number = grepl("^\\p{N}", after, perl = TRUE), closer = end > pos + nchar(punct) - 1L,
       preceding = if (nzchar(before)) substr(before, nchar(before), nchar(before)) else "",
       gap = gap, before = before, tail.text = tail.text, after = after, new.physical = new.physical,
       protected = in.token)
}

# Decide whether a full stop after a known month abbreviation ends the sentence.
.monthEndsSentence <- function(candidate, aggressive) {
  # A day is 1 to 31, with an optional leading zero or ordinal suffix. A four-digit year also suggests a date.
  day <- "(?:0?[1-9]|[12][0-9]|3[01])(?:st|nd|rd|th)?"
  # Match a whole token after ordinary spacing. Exclude units, decimals and thousands separators.
  date.right <- paste0("^\\h+(?:", day, "|[1-9][0-9]{3})(?![\\p{L}\\p{M}\\p{N}_]|[.,][0-9])")
  if (!candidate$closer && candidate$number &&
      grepl(date.right, candidate$tail.text, ignore.case = TRUE, perl = TRUE)) return(FALSE)

  # A familiar starter, a closing mark or a number outside the date pattern favours a boundary.
  if (candidate$starter || candidate$closer || candidate$number) return(TRUE)

  # A separate day token before the month keeps a phrase such as the 12 Sept. London edition together.
  # The look-behind excludes digits attached to a word, a longer number or a decimal point.
  before.month <- substr(candidate$before, 1L, nchar(candidate$before) - nchar(candidate$word))
  date.left <- paste0("(?<![\\p{L}\\p{M}\\p{N}_.])", day, "\\h+$")
  aggressive && !grepl(date.left, before.month, ignore.case = TRUE, perl = TRUE)
}

# Abbreviation classes can veto a split after a single period. The first matching class takes precedence.
.periodAbbreviation <- function(candidate, abbreviations, aggressive) {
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
  # Month spellings can also be names. Check the date context before applying the general flexible rule.
  flexible <- lower.word %in% abbreviations$flexible
  if (flexible && lower.word %in% .month.abbreviations && (candidate$number || candidate$upper)) {
    return(list(rule = "S_MONTH", keep = !.monthEndsSentence(candidate, aggressive), chk12 = TRUE))
  }

  # Dotted acronyms and initials may terminate a sentence, especially before common starters.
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
  if (candidate$number) return("S_NEXT_NUMBER")
  if (candidate$closer) return("S_CLOSING_MARK")
  if (candidate$upper && nzchar(word) && nchar(word) <= 3L) return("S_SHORT_WORD")
  NULL
}

# Reporting verbs after a quoted utterance suggest that the host sentence continues.
.sentenceDialogueTag <- function(candidate) {
  if (!candidate$closer) return(FALSE)
  # Require a closing quote, not merely a closing bracket.
  if (!candidate$quote.closer) return(FALSE)
  verbs <- paste0("said|asked|replied|answered|cried|shouted|whispered|exclaimed|added|continued|",
                  "murmured|thought|wrote|remarked")
  pattern <- paste0("^(?:(?:he|she|they|I|we|you|[\\p{Lu}][\\p{L}\\p{M}]+)\\h+)?(?:", verbs, ")\\b")
  grepl(pattern, candidate$after, perl = TRUE)
}

# Apply the specific protections first; only then consider ordinary sentence boundaries.
.sentenceDecision <- function(candidate, abbreviations, inside.quote, aggressive = TRUE) {
  word <- candidate$word
  single.period <- candidate$punct == "."
  no.gap <- candidate$gap == 0L && !candidate$closer
  can.start <- candidate$upper || candidate$number
  capital.end <- grepl("\\p{Lu}{2}$", word, perl = TRUE)
  numeric <- grepl("^\\p{N}+(?:\\.\\p{N}+)*$", word, perl = TRUE)
  initial <- grepl("^\\p{Lu}$|^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)
  ellipsis <- grepl("^(?:\\.{2,}|\u2026+)$", candidate$punct, perl = TRUE)
  abbreviation <- if (single.period) .periodAbbreviation(candidate, abbreviations, aggressive) else NULL
  split <- FALSE
  ambiguous <- TRUE

  # 1. Protect punctuation inside tokens and punctuation immediately followed by another mark.
  if (candidate$protected) {
    rule <- "S_URL_EMAIL"
  } else if (single.period && no.gap && grepl("\\p{N}$", candidate$preceding, perl = TRUE) &&
             grepl("^\\p{N}", candidate$tail.text, perl = TRUE)) {
    rule <- "S_DECIMAL"
    ambiguous <- FALSE
  } else if (grepl("^[,;:]", candidate$tail.text, perl = TRUE)) {
    rule <- "S_FOLLOWING_PUNCT"
  } else if (grepl("^\\h+[)\\]\\}]", candidate$tail.text, perl = TRUE)) {
    rule <- "S_SEPARATED_CLOSER"
  } else if (single.period && no.gap && initial && grepl("^\\p{Lu}", candidate$tail.text, perl = TRUE)) {
    rule <- "S_DOTTED_INITIAL"
  } else if (single.period && no.gap && grepl("^[:/@_\\-\\p{Ll}\\p{N}]", candidate$tail.text, perl = TRUE)) {
    rule <- "S_EMBEDDED_DOT"
    # A lowercase continuation may instead be an OCR sentence boundary with a missing space.
    ambiguous <- grepl("^\\p{Ll}", candidate$tail.text, perl = TRUE)

  # 2. Ellipses and dialogue need contextual decisions even when there is no intervening whitespace.
  } else if (ellipsis) {
    rule <- "S_ELLIPSIS"
    split <- candidate$starter || (aggressive && candidate$upper)
  } else if (.sentenceDialogueTag(candidate)) {
    rule <- "S_DIALOGUE_TAG"

  # 3. Preserve the existing abbreviation classes and their precedence.
  } else if (!is.null(abbreviation)) {
    rule <- abbreviation$rule
    split <- can.start && !abbreviation$keep

  # 4. A period after a number may be a list label, not a sentence ending.
  } else if (single.period && numeric) {
    rule <- "S_NUMBER_OR_LIST"
    split <- candidate$upper || candidate$starter || (aggressive && !candidate$lower)

  # 5. OCR may lose capitals or spaces. Apply weaker inferences only in aggressive mode.
  } else if (single.period && candidate$lower) {
    rule <- "S_LOWERCASE"
    split <- aggressive && (candidate$new.physical || candidate$next.word == "i")
  } else if (candidate$gap == 0L) {
    rule <- "S_MISSING_SPACE"
    split <- if (single.period) aggressive && candidate$upper else TRUE

  # 6. Question/exclamation marks can end a sentence even before lowercase text.
  } else if (!single.period) {
    rule <- "S_EXCLAMATION_QUESTION"
    split <- TRUE
    ambiguous <- !candidate$upper || candidate$closer
  } else {
    # Keep the existing review classifications, including capital endings and short words.
    review.rule <- .periodReviewRule(candidate, capital.end)
    rule <- if (!is.null(review.rule)) review.rule else if (can.start) "S_DEFAULT" else "S_NEXT_NOT_CAPITAL"
    split <- can.start
    ambiguous <- !candidate$upper || !is.null(review.rule)
  }

  # ChkTeX-like flags remain independent of the selected rule. Ignore protected internal punctuation.
  chk12 <- !candidate$protected && candidate$gap > 0L && single.period &&
    ((!is.null(abbreviation) && abbreviation$chk12) ||
       (candidate$lower && !grepl("[\\p{Lu}@.]", candidate$preceding, perl = TRUE)))
  chk13 <- !candidate$protected && candidate$gap > 0L &&
    (capital.end || (!single.period && grepl("\\p{Lu}$", word, perl = TRUE)))
  # Quote grouping remains optional and is applied last. Only grouped boundaries get sentence review markers.
  review <- inside.quote && split
  if (review) {
    rule <- "S_QUOTE_GROUP"
    split <- FALSE
  }
  flags <- c(if (chk12) "CHK12-like", if (chk13) "CHK13-like", if (review) "inside-curly-quote")
  list(rule = rule, split = split, ambiguous = ambiguous || length(flags) > 0L, flags = flags, review = review)
}

.reflowSentences <- function(text, map.line, map.column, layout.ends, abbreviations, group.quotes, record,
                             aggressive = TRUE) {
  # Discover all maximal punctuation runs, not only those followed by whitespace.
  size <- nchar(text)
  ending.pattern <- "[.!?\u2026]+[\\)\\]\\}\u201d\u2019\"']*"
  positions <- gregexpr(ending.pattern, text, perl = TRUE)[[1L]]
  ends <- positions + attr(positions, "match.length") - 1L
  # The paragraph-final punctuation is recorded separately as a forced ending, exactly once.
  matched <- positions > 0L & ends < size
  positions <- positions[matched]
  ends <- ends[matched]
  protected <- .sentenceProtected(text)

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
    candidate <- .sentenceContext(text, pos, end, map.line, protected)
    # Distinguish a closing quotation mark from an ordinary bracket for dialogue detection.
    candidate$quote.closer <- grepl("[\u201d\u2019\"']", substr(text, pos, end), perl = TRUE)
    decision <- .sentenceDecision(candidate, abbreviations, inside.quote[i], aggressive)
    splits[i] <- decision$split
    reviews[i] <- decision$review
    evidence <- paste(c(paste0("prev=", candidate$word), paste0("next=", candidate$next.word),
                        paste0("punct=", candidate$punct), paste0("starter=", candidate$starter),
                        paste0("capital=", candidate$upper), paste0("number=", candidate$number),
                        paste0("closer=", candidate$closer), paste0("gap=", candidate$gap),
                        paste0("new.physical=", candidate$new.physical), decision$flags), collapse = "; ")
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
