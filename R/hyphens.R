# A fragment starts with a run of Unicode letters (\p{L}) and combining marks (\p{M}). It can include more
# such runs separated by a hyphen or apostrophe. Use the same definition for repair and document counts.
.reflow.word.pattern <- "[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*"

# Decide what to do with a visible wrap hyphen. The join stage applies the choice and records its position.
.reflowHyphen <- function(left, right, lookup, count.intact, aggressive) {
  # A numeral on either side of a hyphen or en dash can be part of a range, such as 12–14.
  if (grepl("\\p{N}[-\u2010\u2011\u2013]$", left, perl = TRUE) && grepl("^\\p{N}", right, perl = TRUE)) {
    return(list(rule = "H_NUMBER_RANGE", choice = "retain", ambiguous = TRUE,
                evidence = "Numerals flank a hyphen or en dash at the wrap."))
  }

  # Elsewhere, a dash is punctuation. Preserve it and separate it from the next line by a space.
  if (grepl("[\u2013\u2014]$", left, perl = TRUE)) {
    return(list(rule = "H_DASH", choice = "space", ambiguous = TRUE, evidence = "Dash at a physical line ending."))
  }

  # Require the letter fragments to touch the line boundary on both sides of the wrap hyphen.
  left.match <- regexpr(paste0(.reflow.word.pattern, "[-\u2010\u2011\u00ad]$"), left, perl = TRUE)
  right.match <- regexpr(paste0("^", .reflow.word.pattern), right, perl = TRUE)
  if (left.match[1L] < 0L || right.match[1L] < 0L) {
    return(list(rule = "H_NONLEXICAL", choice = "space", ambiguous = TRUE,
                evidence = "Could not extract two alphabetic fragments."))
  }

  left.word <- regmatches(left, left.match)
  hyphen <- substr(left.word, nchar(left.word), nchar(left.word))
  left.word <- substr(left.word, 1L, nchar(left.word) - 1L)
  right.word <- regmatches(right, right.match)
  evidence <- paste0("left=", left.word, "; right=", right.word)

  # A soft hyphen marks a discretionary break. A non-breaking hyphen must be kept.
  if (hyphen == "\u00ad") {
    return(list(rule = "H_SOFT", choice = "drop", ambiguous = FALSE,
                evidence = paste0(evidence, "; soft hyphen (U+00AD)")))
  }
  if (hyphen == "\u2011") {
    return(list(rule = "H_NONBREAKING", choice = "retain", ambiguous = TRUE,
                evidence = paste0(evidence, "; non-breaking hyphen (U+2011)")))
  }

  # Compare both complete spellings and both fragments. Use ASCII hyphens for the dictionary query
  # while keeping the original glyphs available for output.
  fused <- paste0(left.word, right.word)
  hyphenated <- paste0(left.word, "-", right.word)
  candidates <- gsub("[\u2010\u2011]", "-", c(fused, hyphenated, left.word, right.word), perl = TRUE)
  known <- lookup(candidates)
  if (!is.logical(known) || length(known) != 4L) stop("Invalid dictionary result for wrap hyphen.")
  counts <- count.intact(c(fused, hyphenated))
  evidence <- paste0(evidence, "; joined=", fused, "; hyphenated=", hyphenated,
                     "; known(joined/hyphenated/left/right)=", paste(known, collapse = "/"),
                     "; intact counts=", paste(counts, collapse = "/"))

  # Spelling is evidence for a visible wrap hyphen, so keep the chosen action available for review.
  decision <- .lexicalHyphenDecision(left.word, right.word, known, counts, aggressive)
  c(decision, list(ambiguous = TRUE, evidence = evidence))
}

# Apply the lexical rules in order. The first matching rule supplies the audit label and the action.
.lexicalHyphenDecision <- function(left.word, right.word, known, counts, aggressive) {
  joined <- isTRUE(known[1L])
  hyphenated <- isTRUE(known[2L])
  both.fragments <- all(known[3:4] %in% TRUE)

  # Suspended compounds keep their separating space, as in first- and second-order.
  if (tolower(right.word) %in% c("and", "or", "to", "but") && (isTRUE(known[3L]) || nchar(left.word) > 1L)) {
    return(list(rule = "H_SUSPENDED", choice = "space"))
  }

  # Prefer a spelling used intact elsewhere in this document. Keep the hyphen on a tie.
  if (counts[1L] > 0L && counts[2L] == 0L) return(list(rule = "H_ATTESTED_JOIN", choice = "drop"))
  if (counts[2L] > 0L && counts[1L] == 0L) return(list(rule = "H_ATTESTED_HYPHEN", choice = "retain"))
  if (all(counts > 0L)) {
    choice <- if (aggressive && counts[1L] > counts[2L]) "drop" else "retain"
    return(list(rule = "H_BOTH_ATTESTED", choice = choice))
  }

  # A capital on the right can begin a proper name or acronym. Retain the hyphen if the counts gave no answer.
  if (grepl("^\\p{Lu}", right.word, perl = TRUE)) return(list(rule = "H_CAPITAL", choice = "retain"))

  # Use recognition of the complete forms first. NA means the dictionary could not give a verdict.
  if (joined && isFALSE(known[2L])) return(list(rule = "H_JOIN_ONLY", choice = "drop"))
  if (aggressive && joined && !both.fragments) return(list(rule = "H_JOIN_FRAGMENT", choice = "drop"))
  if (joined && hyphenated) return(list(rule = "H_BOTH_VALID", choice = "retain"))
  if (hyphenated) return(list(rule = "H_HYPHEN_VALID", choice = "retain"))
  if (joined) return(list(rule = "H_JOIN_UNKNOWN_HYPHEN", choice = if (aggressive) "drop" else "retain"))

  # Two valid fragments can form a productive compound even when neither complete form is recognised.
  if (both.fragments) return(list(rule = "H_COMPOUND", choice = "retain"))

  # This is deliberately weak evidence. Match the complete right fragment against a list of common suffixes.
  suffix <- paste0("^(ation|isation|ization|tion|sion|ment|ness|able|ible|ically|ology|graphy|ing|edly|ously|",
                   "ity|ism|ist|ive|less|ful|ance|ence|ally|ly)$")
  if (aggressive && grepl(suffix, tolower(right.word))) return(list(rule = "H_SUFFIX", choice = "drop"))
  list(rule = "H_UNKNOWN", choice = "retain")
}

# Count spellings as they appear in the original document. Build the table only when a rule asks for it.
.newReflowSpellingCounts <- function(lines, groups) {
  counts <- NULL
  # Treat typographic hyphens as the same spelling as an ASCII hyphen. Keep letters case-insensitive.
  spellingKey <- function(words) tolower(gsub("[\u2010\u2011]", "-", words, perl = TRUE))

  function(words) {
    if (is.null(counts)) {
      # Look only at pairs that reflow may join. A paragraph boundary cannot split one word into fragments.
      left <- unlist(lapply(groups, utils::head, -1L), use.names = FALSE)
      right <- unlist(lapply(groups, function(ids) ids[-1L]), use.names = FALSE)
      left.pattern <- paste0(.reflow.word.pattern, "[-\u2010\u2011\u00ad]$")
      right.pattern <- paste0("^", .reflow.word.pattern)
      wrap <- grepl(left.pattern, lines[left], perl = TRUE) & grepl(right.pattern, lines[right], perl = TRUE)

      # Remove both fragments before counting. Otherwise pieces such as `inter-` and `national` could
      # be counted as independent evidence for another repair. Other words on these lines remain intact.
      intact <- lines
      if (any(wrap)) {
        intact[left[wrap]] <- sub(left.pattern, "", intact[left[wrap]], perl = TRUE)
        intact[right[wrap]] <- sub(right.pattern, "", intact[right[wrap]], perl = TRUE)
      }
      tokens <- unlist(regmatches(intact, gregexpr(.reflow.word.pattern, intact, perl = TRUE)), use.names = FALSE)
      frequency <- table(spellingKey(as.character(tokens)))
      counts <<- structure(as.integer(frequency), names = names(frequency))
    }
    result <- unname(counts[spellingKey(words)])
    result[is.na(result)] <- 0L
    result
  }
}
