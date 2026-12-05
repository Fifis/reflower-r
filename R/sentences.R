# A small set of common opening words helps decide whether a period can end a sentence.
.sentence.starters <- c("I", "He", "She", "It", "We", "They", "You", "The", "This", "That", "These", "Those",
                        "There", "Here", "Then", "However", "Nevertheless", "But", "And", "Moreover",
                        "Therefore", "Thus", "Meanwhile", "Although", "When", "After", "Before", "If", "For",
                        "In", "On", "At", "As", "A", "An", "What", "Who", "Why", "How", "Next", "Instead", "Finally")

# Find approximate URL, email and DOI spans once per paragraph.
.sentenceProtected <- function(text, petals) {
  # Include URL paths and queries. Email domains must contain at least one dot.
  patterns <- c(if (petals[["S_URL_EMAIL"]]) {
    c("\\b(?:https?://|ftp://|www\\.)[^\\h\\v<>\"'\u201c\u201d\u2018\u2019]+",
      "[\\p{L}\\p{N}._%+-]+@[\\p{L}\\p{N}-]+(?:\\.[\\p{L}\\p{N}-]+)+")
  }, if (petals[["S_DOI"]]) .sentence.doi.pattern)
  if (!length(patterns)) return(list(starts = integer(), ends = integer(), rules = character()))
  pattern <- paste0("(?i)(?:", paste(patterns, collapse = "|"), ")")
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
.periodReviewRule <- function(candidate, capital.end, petals) {
  word <- candidate$word
  if (petals[["S_CAPITAL_END"]] && capital.end) return("S_CAPITAL_END")
  if (petals[["S_NEXT_NUMBER"]] && candidate$number) return("S_NEXT_NUMBER")
  if (petals[["S_CLOSING_MARK"]] && candidate$closer) return("S_CLOSING_MARK")
  if (petals[["S_SHORT_WORD"]] && candidate$upper && nzchar(word) && nchar(word) <= 3L) return("S_SHORT_WORD")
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
.sentenceDecision <- function(candidate, abbreviations, inside.quote, inside.bracket, petals) {
  word <- candidate$word
  single.period <- candidate$punct == "."
  no.gap <- candidate$gap == 0L && !candidate$closer
  can.start <- candidate$upper || candidate$number
  capital.end <- grepl("\\p{Lu}{2}$", word, perl = TRUE)
  numeric <- grepl("^\\p{N}+(?:\\.\\p{N}+)*$", word, perl = TRUE)
  initial <- grepl("^\\p{Lu}$|^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)
  # Compare spaced and contiguous ellipses as the same punctuation while keeping their spelling in the audit.
  ellipsis <- grepl("^(?:\\.{2,}|\u2026+)$", gsub("\\h+", "", candidate$punct, perl = TRUE), perl = TRUE)
  abbreviation <- if (single.period) .periodAbbreviation(candidate, abbreviations, petals)
  rule <- petal <- NULL
  split <- FALSE
  ambiguous <- TRUE

  # 1. Protect punctuation inside tokens and punctuation immediately followed by another mark.
  if (candidate$protected) {
    rule <- candidate$protected.rule
  } else if (petals[["S_DECIMAL"]] && single.period && .sentenceDecimalPoint(candidate)) {
    rule <- "S_DECIMAL"
    ambiguous <- FALSE
  } else if (petals[["S_FOLLOWING_PUNCT"]] &&
             (grepl("^[,;:]", candidate$tail.text, perl = TRUE) ||
              (candidate$closer && grepl("^[.!?\u2026]", candidate$tail.text, perl = TRUE)))) {
    rule <- "S_FOLLOWING_PUNCT"
  } else if (petals[["S_SEPARATED_CLOSER"]] && grepl("^\\h+[)\\]\\}]", candidate$tail.text, perl = TRUE)) {
    rule <- "S_SEPARATED_CLOSER"
  } else if (petals[["S_DOTTED_INITIAL"]] && single.period && no.gap && initial &&
             grepl("^\\p{Lu}", candidate$tail.text, perl = TRUE)) {
    rule <- "S_DOTTED_INITIAL"
  } else if (petals[["S_ABBREVIATION_INTERNAL"]] && single.period && no.gap &&
             .insideKnownAbbreviation(candidate, abbreviations)) {
    rule <- "S_ABBREVIATION_INTERNAL"
  } else if (petals[["S_EMBEDDED_DOT"]] && single.period && no.gap &&
             grepl("^[:/@_\\-\\p{Ll}\\p{N}]", candidate$tail.text, perl = TRUE)) {
    rule <- "S_EMBEDDED_DOT"
    # A lowercase continuation may instead be an OCR sentence boundary with a missing space.
    ambiguous <- grepl("^\\p{Ll}", candidate$tail.text, perl = TRUE)

  # 2. Ellipses and dialogue need contextual decisions even when there is no intervening whitespace.
  } else if (petals[["S_DIALOGUE_TAG"]] && .sentenceDialogueTag(candidate)) {
    rule <- "S_DIALOGUE_TAG"
  } else if (petals[["S_ELLIPSIS"]] && ellipsis) {
    rule <- "S_ELLIPSIS"
    if (!candidate$starter && candidate$upper && petals[["S_ELLIPSIS_BEFORE_CAPITAL"]]) {
      petal <- "S_ELLIPSIS_BEFORE_CAPITAL"
    }
    split <- candidate$starter || !is.null(petal)

  # 3. Preserve the existing abbreviation classes and their precedence.
  } else if (!is.null(abbreviation)) {
    rule <- abbreviation$rule
    petal <- abbreviation$petal
    split <- can.start && !abbreviation$keep

  # 4. A line-leading list number introduces its item. Other numbers can end a sentence.
  } else if (candidate$list.label) {
    rule <- "S_LIST_LABEL"
  } else if (petals[["S_NUMBER_OR_LIST"]] && single.period && numeric) {
    rule <- "S_NUMBER_OR_LIST"
    split <- candidate$upper || candidate$starter
    if (!split && !candidate$lower && petals[["S_NUMBER_OR_LIST_WEAK"]]) {
      petal <- "S_NUMBER_OR_LIST_WEAK"
      split <- TRUE
    }

  # 5. OCR may lose capitals or spaces. The weaker refinements have their own switches.
  } else if (petals[["S_LOWERCASE"]] && single.period && candidate$lower) {
    rule <- "S_LOWERCASE"
    split <- petals[["S_LOWERCASE_AT_WRAP"]] && (candidate$new.physical || candidate$next.word == "i")
    if (split) petal <- "S_LOWERCASE_AT_WRAP"
  } else if (petals[["S_MISSING_SPACE"]] && candidate$gap == 0L) {
    rule <- "S_MISSING_SPACE"
    if (single.period && candidate$upper && petals[["S_MISSING_SPACE_BEFORE_CAPITAL"]]) {
      petal <- "S_MISSING_SPACE_BEFORE_CAPITAL"
    }
    split <- !single.period || !is.null(petal)

  # 6. Question/exclamation marks can end a sentence even before lowercase text.
  } else if (petals[["S_EXCLAMATION_QUESTION"]] && !single.period && !ellipsis) {
    rule <- "S_EXCLAMATION_QUESTION"
    split <- TRUE
    ambiguous <- !candidate$upper || candidate$closer
  } else if (single.period) {
    # Review classifications take precedence. With no applicable petal, keep the text joined without an audit row.
    rule <- .periodReviewRule(candidate, capital.end, petals)
    if (!is.null(rule)) {
      split <- can.start
    } else if (petals[["S_DEFAULT"]] && candidate$upper) {
      rule <- "S_DEFAULT"
      split <- TRUE
      ambiguous <- FALSE
    } else if (petals[["S_NEXT_NOT_CAPITAL"]] && !can.start) {
      rule <- "S_NEXT_NOT_CAPITAL"
    }
  }

  if (is.null(rule)) return(NULL)

  # ChkTeX-like flags remain independent of the selected rule. Ignore protected internal punctuation.
  chk12 <- petals[["S_CHKTEX_12"]] && !candidate$protected && candidate$gap > 0L && single.period &&
    ((!is.null(abbreviation) && abbreviation$chk12) ||
       (candidate$lower && !grepl("[\\p{Lu}@.]", candidate$preceding, perl = TRUE)))
  chk13 <- petals[["S_CHKTEX_13"]] && !candidate$protected && candidate$gap > 0L &&
    (capital.end || (!single.period && grepl("\\p{Lu}$", word, perl = TRUE)))
  # Keep a matched parenthetical together. Optional quote grouping can also keep speech in one output line.
  parenthetical <- petals[["S_PARENTHETICAL"]] && inside.bracket && split
  review <- petals[["S_QUOTE_GROUP"]] && !parenthetical && inside.quote && split
  if (parenthetical || review) {
    rule <- if (parenthetical) "S_PARENTHETICAL" else "S_QUOTE_GROUP"
    split <- FALSE
  }
  flags <- c(if (!is.null(petal)) paste0("petal=", petal), if (chk12) "CHK12-like", if (chk13) "CHK13-like",
             if (parenthetical) "inside-brackets", if (review) "inside-quote")
  list(rule = rule, split = split, ambiguous = ambiguous || length(flags) > 0L, flags = flags, review = review)
}

.reflowSentences <- function(text, map.line, map.column, layout.ends, abbreviations, record, petals) {
  size <- nchar(text)
  discretionary <- startsWith(names(petals), "S_") & names(petals) != "S_PARAGRAPH_END"
  if (any(petals[discretionary])) {
    # Discover punctuation runs and the matched delimiters that affect them.
    protected <- .sentenceProtected(text, petals)
    candidates <- .sentenceCandidates(text, petals[["S_QUOTE_GROUP"]], protected)
    positions <- candidates$positions
    ends <- candidates$ends

    # Save the terminal candidate for the forced paragraph ending. Audit earlier candidates with an active rule.
    splits <- reviews <- logical(length(positions))
    for (i in which(ends < size)) {
      pos <- positions[i]
      end <- ends[i]
      candidate <- .sentenceContext(text, i, candidates, map.line, protected)
      candidate$list.label <- petals[["S_LIST_LABEL"]] && candidate$punct == "." &&
        .sentenceListLabel(candidate, pos, map.line)
      decision <- .sentenceDecision(candidate, abbreviations, candidates$quote.inside[i],
                                    candidates$bracket.inside[i], petals)
      if (is.null(decision)) next
      reviews[i] <- decision$review
      evidence <- paste(c(paste0("prev=", candidate$word), paste0("next=", candidate$next.word),
                          paste0("punct=", candidate$punct), paste0("starter=", candidate$starter),
                          paste0("capital=", candidate$upper), paste0("number=", candidate$number),
                          paste0("closer=", candidate$closer), paste0("gap=", candidate$gap),
                          paste0("new.physical=", candidate$new.physical), decision$flags), collapse = "; ")
      context <- substr(text, max(1L, pos - 70L), min(size, end + 70L))
      choice <- if (decision$split) "split" else "keep"
      alternative <- if (decision$split) "keep" else "split"
      # Split where the audit says so: the rule's choice, or the user's override of it.
      splits[i] <- record(map.line[pos], map.column[pos], "sentence", decision$rule, choice, alternative,
                          decision$ambiguous, evidence, context) == "split"
    }
    terminal <- length(ends) > 0L && utils::tail(ends, 1L) == size
    end.pos <- if (terminal) utils::tail(positions, 1L) else size
    sentence.ends <- ends[splits]
    review.positions <- ends[reviews]
  } else {
    # With all the sentence rules off, locate only the required structural ending.
    punctuation <- .terminalSentencePunctuation(text)
    terminal <- punctuation > 0L
    end.pos <- if (terminal) punctuation else size
    sentence.ends <- review.positions <- integer()
  }

  # Always close the paragraph. Anchor to its terminal punctuation, or to the last character if there is none.
  record(map.line[end.pos], map.column[end.pos], "sentence", "S_PARAGRAPH_END", "split", "", FALSE,
         paste0("Forced paragraph ending; terminal punctuation=", terminal), substr(text, max(1L, size - 99L), size))
  # Layout and sentence decisions may identify the same position. Keep a single ordered list of output ends.
  list(ends = sort(unique(c(layout.ends, sentence.ends, size))), review.positions = review.positions)
}
