# A small set of common opening words helps decide whether a period can end a sentence.
.sentence.starters <- c("I", "He", "She", "It", "We", "They", "You", "The", "This", "That", "These", "Those",
                        "There", "Here", "Then", "However", "Nevertheless", "But", "And", "Moreover",
                        "Therefore", "Thus", "Meanwhile", "Although", "When", "After", "Before", "If", "For",
                        "In", "On", "At", "As", "A", "An", "What", "Who", "Why", "How", "Next", "Instead", "Finally")

# Find approximate URL, email and DOI spans once per paragraph.
.sentenceProtected <- function(text) {
  # Include URL paths and queries; email domains must contain at least one dot.
  pattern <- paste0("(?i)(?:\\b(?:https?://|ftp://|www\\.)[^\\h\\v<>\"'\u201c\u201d\u2018\u2019]+|",
                    "[\\p{L}\\p{N}._%+-]+@[\\p{L}\\p{N}-]+(?:\\.[\\p{L}\\p{N}-]+)+|",
                    .sentence.doi.pattern, ")")
  at <- gregexpr(pattern, text, perl = TRUE)[[1L]]
  if (at[1L] < 0L) return(list(starts = integer(), ends = integer(), rules = character()))
  tokens <- regmatches(text, list(at))[[1L]]
  # Leave trailing punctuation, closing marks and superscript footnotes available to the sentence rules.
  tokens <- sub("[.!?\u2026,;:)\\]\\}\u00b9\u00b2\u00b3\u2070\u2074-\u2079]+$", "", tokens, perl = TRUE)
  rules <- ifelse(grepl("^10\\.[0-9]{4,9}/", tokens, perl = TRUE), "S_DOI", "S_URL_EMAIL")
  list(starts = as.integer(at), ends = as.integer(at + nchar(tokens) - 1L), rules = rules)
}

# Read the tokens and punctuation around a candidate for use in both the decision and the audit.
.sentenceContext <- function(text, i, candidates, map.line, protected) {
  pos <- candidates$positions[i]
  punct.end <- candidates$punct.ends[i]
  end <- candidates$ends[i]
  before <- substr(text, 1L, pos - 1L)
  tail.text <- substring(text, end + 1L)
  # Measure the actual gap before skipping opening quotes or brackets.
  gap <- nchar(tail.text) - nchar(sub("^\\h+", "", tail.text, perl = TRUE))
  after <- sub("^[\\h\u201c\u2018\"'(\\[\\{]+", "", tail.text, perl = TRUE)
  punct <- substr(text, pos, punct.end)
  word <- regmatches(before, regexpr("[\\p{L}\\p{M}\\p{N}]+(?:\\.[\\p{L}\\p{M}\\p{N}]+)*$", before, perl = TRUE))
  if (!length(word)) word <- ""
  next.word <- sub("[^\\p{L}\\p{M}\\p{N}].*$", "", after, perl = TRUE)
  # The first meaningful character on the right may have come from another physical line.
  next.pos <- end + nchar(tail.text) - nchar(after) + 1L
  new.physical <- next.pos <= length(map.line) && !is.na(map.line[next.pos]) &&
    !is.na(map.line[pos]) && map.line[next.pos] != map.line[pos]
  # A candidate is protected when its whole punctuation run lies inside a recognised token.
  token <- match(TRUE, pos >= protected$starts & punct.end <= protected$ends, nomatch = 0L)
  list(word = word, next.word = next.word, punct = punct, starter = next.word %in% .sentence.starters,
       upper = grepl("^\\p{Lu}", after, perl = TRUE), lower = grepl("^\\p{Ll}", after, perl = TRUE),
       number = grepl("^\\.?\\p{N}", after, perl = TRUE),
       closer = candidates$closer[i], quote.closer = candidates$quote.closer[i],
       preceding = if (nzchar(before)) substr(before, nchar(before), nchar(before)) else "",
       gap = gap, before = before, tail.text = tail.text, after = after, new.physical = new.physical,
       protected = token > 0L, protected.rule = if (token) protected$rules[token] else "")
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
  # Capitalised sentence starters suggest a new sentence. The pronoun I also occurs in ordinary dialogue tags.
  if (!candidate$quote.closer || (candidate$starter && candidate$next.word != "I")) return(FALSE)
  verbs <- paste0("said|asked|replied|answered|cried|shouted|whispered|exclaimed|added|continued|",
                  "murmured|thought|wrote|remarked")
  pattern <- paste0("^(?:(?:he|she|they|I|we|you|[\\p{Lu}][\\p{L}\\p{M}]+)\\h+)?(?:", verbs, ")\\b")
  grepl(pattern, candidate$after, perl = TRUE)
}

# Apply the specific protections first; only then consider ordinary sentence boundaries.
.sentenceDecision <- function(candidate, abbreviations, inside.quote, inside.bracket, aggressive = TRUE) {
  word <- candidate$word
  single.period <- candidate$punct == "."
  no.gap <- candidate$gap == 0L && !candidate$closer
  can.start <- candidate$upper || candidate$number
  capital.end <- grepl("\\p{Lu}{2}$", word, perl = TRUE)
  numeric <- grepl("^\\p{N}+(?:\\.\\p{N}+)*$", word, perl = TRUE)
  initial <- grepl("^\\p{Lu}$|^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)
  # Compare spaced and contiguous ellipses as the same punctuation while keeping their spelling in the audit.
  ellipsis <- grepl("^(?:\\.{2,}|\u2026+)$", gsub("\\h+", "", candidate$punct, perl = TRUE), perl = TRUE)
  abbreviation <- if (single.period) .periodAbbreviation(candidate, abbreviations, aggressive) else NULL
  split <- FALSE
  ambiguous <- TRUE

  # 1. Protect punctuation inside tokens and punctuation immediately followed by another mark.
  if (candidate$protected) {
    rule <- candidate$protected.rule
  } else if (single.period && .sentenceDecimalPoint(candidate)) {
    rule <- "S_DECIMAL"
    ambiguous <- FALSE
  } else if (grepl("^[,;:]", candidate$tail.text, perl = TRUE) ||
             (candidate$closer && grepl("^[.!?\u2026]", candidate$tail.text, perl = TRUE))) {
    rule <- "S_FOLLOWING_PUNCT"
  } else if (grepl("^\\h+[)\\]\\}]", candidate$tail.text, perl = TRUE)) {
    rule <- "S_SEPARATED_CLOSER"
  } else if (single.period && no.gap && initial && grepl("^\\p{Lu}", candidate$tail.text, perl = TRUE)) {
    rule <- "S_DOTTED_INITIAL"
  } else if (single.period && no.gap && .insideKnownAbbreviation(candidate, abbreviations)) {
    rule <- "S_ABBREVIATION_INTERNAL"
  } else if (single.period && no.gap && grepl("^[:/@_\\-\\p{Ll}\\p{N}]", candidate$tail.text, perl = TRUE)) {
    rule <- "S_EMBEDDED_DOT"
    # A lowercase continuation may instead be an OCR sentence boundary with a missing space.
    ambiguous <- grepl("^\\p{Ll}", candidate$tail.text, perl = TRUE)

  # 2. Ellipses and dialogue need contextual decisions even when there is no intervening whitespace.
  } else if (.sentenceDialogueTag(candidate)) {
    rule <- "S_DIALOGUE_TAG"
  } else if (ellipsis) {
    rule <- "S_ELLIPSIS"
    split <- candidate$starter || (aggressive && candidate$upper)

  # 3. Preserve the existing abbreviation classes and their precedence.
  } else if (!is.null(abbreviation)) {
    rule <- abbreviation$rule
    split <- can.start && !abbreviation$keep

  # 4. A line-leading list number introduces its item. Other numbers can end a sentence.
  } else if (single.period && candidate$list.label) {
    rule <- "S_LIST_LABEL"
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
  # Keep a matched parenthetical together. Optional quote grouping can also keep speech in one output line.
  parenthetical <- inside.bracket && split
  review <- !parenthetical && inside.quote && split
  if (parenthetical || review) {
    rule <- if (parenthetical) "S_PARENTHETICAL" else "S_QUOTE_GROUP"
    split <- FALSE
  }
  flags <- c(if (chk12) "CHK12-like", if (chk13) "CHK13-like",
             if (parenthetical) "inside-brackets", if (review) "inside-quote")
  list(rule = rule, split = split, ambiguous = ambiguous || length(flags) > 0L, flags = flags, review = review)
}

.reflowSentences <- function(text, map.line, map.column, layout.ends, abbreviations, group.quotes, record,
                             aggressive = TRUE) {
  # Discover punctuation runs and the matched delimiters that affect them.
  size <- nchar(text)
  protected <- .sentenceProtected(text)
  candidates <- .sentenceCandidates(text, group.quotes, protected)
  positions <- candidates$positions
  ends <- candidates$ends

  # Save the terminal candidate for the forced paragraph ending. Audit every earlier candidate at its source.
  splits <- reviews <- logical(length(positions))
  for (i in which(ends < size)) {
    pos <- positions[i]
    end <- ends[i]
    candidate <- .sentenceContext(text, i, candidates, map.line, protected)
    candidate$list.label <- candidate$punct == "." && .sentenceListLabel(candidate, pos, map.line)
    decision <- .sentenceDecision(candidate, abbreviations, candidates$quote.inside[i],
                                  candidates$bracket.inside[i], aggressive)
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
  terminal <- length(ends) > 0L && utils::tail(ends, 1L) == size
  end.pos <- if (terminal) utils::tail(positions, 1L) else size
  record(map.line[end.pos], map.column[end.pos], "sentence", "S_PARAGRAPH_END", "split", "", FALSE,
         paste0("Forced paragraph ending; terminal punctuation=", terminal), substr(text, max(1L, size - 99L), size))
  # Layout and sentence decisions may identify the same position. Keep a single ordered list of output ends.
  list(ends = sort(unique(c(layout.ends, ends[splits], size))), review.positions = ends[reviews])
}
