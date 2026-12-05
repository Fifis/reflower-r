# A fragment starts with a run of Unicode letters (\p{L}) and combining marks (\p{M}). It can include more
# such runs separated by a hyphen or apostrophe. Use the same definition for repair and document counts.
.reflow.word.pattern <- "[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*"

# These lexical petals use dictionary acceptance or occurrences of the intact spelling.
.hyphen.dictionary.petals <- c("H_SUSPENDED", "H_JOIN_ONLY", "H_JOIN_FRAGMENT", "H_BOTH_VALID", "H_HYPHEN_VALID",
                               "H_JOIN_UNKNOWN_HYPHEN", "H_COMPOUND")
.hyphen.attestation.petals <- c("H_ATTESTED_JOIN", "H_ATTESTED_HYPHEN", "H_BOTH_ATTESTED")

# Decide what to do with a visible wrap hyphen. The join stage applies the choice and records its position.
.reflowHyphen <- function(left, right, lookup, count.intact, petals) {
  # A numeral on either side of a hyphen or en dash can be part of a range, such as 12–14.
  if (petals[["H_NUMBER_RANGE"]] &&
      grepl("\\p{N}[-\u2010\u2011\u2013]$", left, perl = TRUE) && grepl("^\\p{N}", right, perl = TRUE)) {
    return(list(rule = "H_NUMBER_RANGE", choice = "retain", ambiguous = TRUE,
                evidence = "Numerals flank a hyphen or en dash at the wrap."))
  }

  # Elsewhere, a dash is punctuation. Preserve it and separate it from the next line by a space.
  if (grepl("[\u2013\u2014]$", left, perl = TRUE)) {
    if (!petals[["H_DASH"]]) return(NULL)
    return(list(rule = "H_DASH", choice = "space", ambiguous = TRUE, evidence = "Dash at a physical line ending."))
  }

  # Require the letter fragments to touch the line boundary on both sides of the wrap hyphen.
  left.match <- regexpr(paste0(.reflow.word.pattern, "[-\u2010\u2011\u00ad]$"), left, perl = TRUE)
  right.match <- regexpr(paste0("^", .reflow.word.pattern), right, perl = TRUE)
  if (left.match[1L] < 0L || right.match[1L] < 0L) {
    if (!petals[["H_NONLEXICAL"]]) return(NULL)
    return(list(rule = "H_NONLEXICAL", choice = "space", ambiguous = TRUE,
                evidence = "Could not extract two alphabetic fragments."))
  }

  left.word <- regmatches(left, left.match)
  hyphen <- substr(left.word, nchar(left.word), nchar(left.word))
  left.word <- substr(left.word, 1L, nchar(left.word) - 1L)
  right.word <- regmatches(right, right.match)
  evidence <- paste0("left=", left.word, "; right=", right.word)

  # A soft hyphen marks a discretionary break. A non-breaking hyphen can fuse the line without dropping the glyph.
  # A disabled special-character rule leaves the ordinary separator and avoids a spelling query.
  if (hyphen == "\u00ad") {
    if (!petals[["H_SOFT"]]) return(NULL)
    return(list(rule = "H_SOFT", choice = "drop", ambiguous = FALSE,
                evidence = paste0(evidence, "; soft hyphen (U+00AD)")))
  }
  if (hyphen == "\u2011") {
    if (!petals[["H_NONBREAKING"]]) return(NULL)
    return(list(rule = "H_NONBREAKING", choice = "retain", ambiguous = TRUE,
                evidence = paste0(evidence, "; non-breaking hyphen (U+2011)")))
  }

  # Obtain spelling evidence only for relevant petals. Some rules can act from case or attestation alone.
  # Keep the original glyphs for output and use ASCII hyphens in dictionary queries.
  fused <- paste0(left.word, right.word)
  hyphenated <- paste0(left.word, "-", right.word)
  check.words <- any(petals[.hyphen.dictionary.petals])
  known <- rep(NA, 4L)
  if (check.words) {
    candidates <- gsub("[\u2010\u2011]", "-", c(fused, hyphenated, left.word, right.word), perl = TRUE)
    known <- lookup(candidates)
    if (!is.logical(known) || length(known) != 4L) stop("Invalid dictionary result for wrap hyphen.")
  }
  counts <- if (check.words || any(petals[.hyphen.attestation.petals])) {
    count.intact(c(fused, hyphenated))
  } else {
    rep(NA_integer_, 2L)
  }

  # Decline the repair when none of the active rules applies. Preserve the audit label of a parent
  # rule and record the selected refinement alongside its spelling evidence.
  decision <- .lexicalHyphenDecision(left.word, right.word, known, counts, petals)
  if (is.null(decision)) return(NULL)
  evidence <- paste0(evidence, "; joined=", fused, "; hyphenated=", hyphenated,
                     "; known(joined/hyphenated/left/right)=", paste(known, collapse = "/"),
                     "; intact counts=", paste(counts, collapse = "/"))
  if (!is.null(decision$petal)) evidence <- paste0(evidence, "; petal=", decision$petal)
  c(decision, list(ambiguous = TRUE, evidence = evidence))
}

# Apply the lexical rules in order. The first matching rule supplies the audit label and the action.
.lexicalHyphenDecision <- function(left.word, right.word, known, counts, petals) {
  joined <- isTRUE(known[1L])
  hyphenated <- isTRUE(known[2L])
  both.fragments <- all(known[3:4] %in% TRUE)

  # Suspended compounds keep their separating space, as in first- and second-order.
  if (petals[["H_SUSPENDED"]] && tolower(right.word) %in% c("and", "or", "to", "but") &&
      (isTRUE(known[3L]) || nchar(left.word) > 1L)) {
    return(list(rule = "H_SUSPENDED", choice = "space"))
  }

  # Prefer a spelling used intact elsewhere in this document. Keep the hyphen on a tie.
  if (petals[["H_ATTESTED_JOIN"]] && counts[1L] > 0L && counts[2L] == 0L) {
    return(list(rule = "H_ATTESTED_JOIN", choice = "drop"))
  }
  if (petals[["H_ATTESTED_HYPHEN"]] && counts[2L] > 0L && counts[1L] == 0L) {
    return(list(rule = "H_ATTESTED_HYPHEN", choice = "retain"))
  }
  if (petals[["H_BOTH_ATTESTED"]] && all(counts > 0L)) {
    if (petals[["H_BOTH_ATTESTED_PREFER_JOINED"]] && counts[1L] > counts[2L]) {
      return(list(rule = "H_BOTH_ATTESTED", choice = "drop", petal = "H_BOTH_ATTESTED_PREFER_JOINED"))
    }
    return(list(rule = "H_BOTH_ATTESTED", choice = "retain"))
  }

  # A capital on the right can begin a proper name or acronym. Retain the hyphen if the counts gave no answer.
  if (petals[["H_CAPITAL"]] && grepl("^\\p{Lu}", right.word, perl = TRUE)) {
    return(list(rule = "H_CAPITAL", choice = "retain"))
  }

  # Use recognition of the complete forms first. NA means the dictionary could not give a verdict.
  if (petals[["H_JOIN_ONLY"]] && joined && isFALSE(known[2L])) {
    return(list(rule = "H_JOIN_ONLY", choice = "drop"))
  }
  if (petals[["H_JOIN_FRAGMENT"]] && joined && !both.fragments) return(list(rule = "H_JOIN_FRAGMENT", choice = "drop"))
  if (petals[["H_BOTH_VALID"]] && joined && hyphenated) return(list(rule = "H_BOTH_VALID", choice = "retain"))
  if (petals[["H_HYPHEN_VALID"]] && hyphenated) return(list(rule = "H_HYPHEN_VALID", choice = "retain"))
  if (petals[["H_JOIN_UNKNOWN_HYPHEN"]] && joined && is.na(known[2L])) {
    if (petals[["H_JOIN_UNKNOWN_HYPHEN_DROP"]]) {
      return(list(rule = "H_JOIN_UNKNOWN_HYPHEN", choice = "drop", petal = "H_JOIN_UNKNOWN_HYPHEN_DROP"))
    }
    return(list(rule = "H_JOIN_UNKNOWN_HYPHEN", choice = "retain"))
  }

  # Two valid fragments can form a productive compound even when neither complete form is recognised.
  if (petals[["H_COMPOUND"]] && both.fragments) return(list(rule = "H_COMPOUND", choice = "retain"))

  # This is deliberately weak evidence. Match the complete right fragment against a list of common suffixes.
  suffix <- paste0("^(ation|isation|ization|tion|sion|ment|ness|able|ible|ically|ology|graphy|ing|edly|ously|",
                   "ity|ism|ist|ive|less|ful|ance|ence|ally|ly)$")
  if (petals[["H_SUFFIX"]] && !joined && !hyphenated && grepl(suffix, tolower(right.word))) {
    return(list(rule = "H_SUFFIX", choice = "drop"))
  }
  if (petals[["H_UNKNOWN"]]) list(rule = "H_UNKNOWN", choice = "retain")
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
