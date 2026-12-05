# A fragment starts with a run of Unicode letters (\p{L}) and combining marks (\p{M}). It can include more
# such runs separated by a hyphen or apostrophe. Use the same definition for repair and document counts.
.reflow.word.pattern <- "[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*"

# These lexical petals use dictionary acceptance or occurrences of the intact spelling.
.hyphen.dictionary.petals <- c("H_SUSPENDED", "H_JOIN_ONLY", "H_JOIN_FRAGMENT", "H_BOTH_VALID", "H_HYPHEN_VALID",
                               "H_JOIN_UNKNOWN_HYPHEN", "H_COMPOUND")
.hyphen.attestation.petals <- c("H_ATTESTED_JOIN", "H_ATTESTED_HYPHEN", "H_BOTH_ATTESTED")

# Decide what to do with a visible wrap hyphen. The join stage applies the choice and records its position.
# `support` can supply further evidence: `entry` (is a hyphenated spelling listed in the dictionary?), `dialect`
# (verdicts of the other English dictionary) and `pattern` (is the break a hyphenation-pattern point?).
.reflowHyphen <- function(left, right, lookup, count.intact, petals, support = list()) {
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

  # In a suspended form such as pre-, peri- and post-war, punctuation can wrap to the next physical line.
  # The left pattern ends ($) with a letter or combining mark and a visible hyphen. The right pattern
  # starts (^) with one of the listed punctuation marks. Keep the hyphen and attach the punctuation.
  if (petals[["H_BEFORE_PUNCT"]] && grepl("[\\p{L}\\p{M}][-\u2010\u2011]$", left, perl = TRUE) &&
      grepl("^[,;:.!?)\\]}]", right, perl = TRUE)) {
    return(list(rule = "H_BEFORE_PUNCT", choice = "retain", ambiguous = TRUE,
                evidence = "Punctuation follows the wrap hyphen."))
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
  extra <- character()

  # Hunspell can accept a hyphenated form on the strength of its parts. Check whether the complete
  # hyphenated spelling has an entry of its own. A definite absence turns its positive verdict into NA
  # so the cascade cannot use recognition of the parts as evidence for the full spelling.
  if (check.words && petals[["H_EXACT_ENTRY"]] && isTRUE(known[2L]) && !is.null(support$entry)) {
    listed <- support$entry(candidates[2L])
    extra <- c(extra, paste0("hyphenated-entry=", listed))
    if (isFALSE(listed)) known[2L] <- NA
  }

  # Record all four verdicts from the other dialect. Flag disagreement only for the two complete
  # spellings with known verdicts after the entry check above. The primary evidence still drives the choice.
  if (check.words && petals[["H_DIALECTS"]] && !is.null(support$dialect)) {
    other <- support$dialect(candidates)
    if (!is.null(other)) {
      extra <- c(extra, paste0("other-dialect(", attr(other, "lang"), ")=", paste(other, collapse = "/")))
      if (any(xor(other[1:2], known[1:2]), na.rm = TRUE)) extra <- c(extra, "dialects-disagree")
    }
  }

  # A break at a point allowed by Liang's hyphenation patterns is weak evidence of a discretionary hyphen.
  pattern <- NA
  if (petals[["H_PATTERN"]] && !is.null(support$pattern)) {
    pattern <- support$pattern(left.word, right.word)
    extra <- c(extra, paste0("pattern-break=", pattern))
  }
  counts <- if (check.words || any(petals[.hyphen.attestation.petals])) {
    count.intact(c(fused, hyphenated))
  } else {
    rep(NA_integer_, 2L)
  }

  # Decline the repair when none of the active rules applies. Preserve the audit label of a parent
  # rule and record the selected refinement alongside its spelling evidence.
  decision <- .lexicalHyphenDecision(left.word, right.word, known, counts, petals, pattern)
  if (is.null(decision)) return(NULL)
  evidence <- paste0(evidence, "; joined=", fused, "; hyphenated=", hyphenated,
                     "; known(joined/hyphenated/left/right)=", paste(known, collapse = "/"),
                     "; intact counts=", paste(counts, collapse = "/"))
  if (!is.null(decision$petal)) evidence <- paste0(evidence, "; petal=", decision$petal)
  if (length(extra)) evidence <- paste0(evidence, "; ", paste(extra, collapse = "; "))
  c(decision, list(ambiguous = TRUE, evidence = evidence))
}

# Apply the lexical rules in order. The first matching rule supplies the audit label and the action.
.lexicalHyphenDecision <- function(left.word, right.word, known, counts, petals, pattern = NA) {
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

  # Try the pattern only after the spelling and compound rules. When neither complete spelling is
  # recognised, a permitted break weakly favours dehyphenation. The suffix rule is the next fallback.
  if (petals[["H_PATTERN"]] && !joined && !hyphenated && isTRUE(pattern)) {
    return(list(rule = "H_PATTERN", choice = "drop"))
  }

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

# Parse a Hyphen (LibreOffice) pattern file. The first line names the encoding and the directives can set
# the minimum fragment lengths. The ordinary Liang patterns use digits to weight gaps between letters.
.parseHyphenation <- function(lines) {
  lines <- trimws(lines[-1L])
  # A setting is a keyword followed by horizontal space (\h+) and an integer on the rest of the line.
  # Strip that leading token (\S+) and its spacing to leave the number, for example 2 in LEFTHYPHENMIN 2.
  setting <- function(name, default) {
    hit <- grep(paste0("^", name, "\\h+[0-9]+$"), lines, value = TRUE, perl = TRUE)
    if (length(hit)) as.integer(sub("^\\S+\\h+", "", hit[1L], perl = TRUE)) else default
  }
  left.min <- setting("LEFTHYPHENMIN", 2L)
  right.min <- setting("RIGHTHYPHENMIN", 3L)

  # Keep ordinary patterns. Skip empty lines, % comments, directive lines beginning with three or more
  # capitals, and slash-bearing patterns whose replacement instructions need a different parser.
  keep <- nzchar(lines) & !startsWith(lines, "%") & !grepl("^[A-Z]{3,}", lines) & !grepl("/", lines, fixed = TRUE)
  lines <- lines[keep]
  keys <- gsub("[0-9]", "", lines)

  # Strip digits from the matching key and save them in an array of gaps, including the two edges.
  # Counting the non-digits seen up to each digit gives the gap index after adding one for the leading
  # edge. For hen5at the key is henat and 5 goes in gap 4, between n and a. Unspecified gaps stay zero.
  values <- lapply(strsplit(lines, "", fixed = TRUE), function(chars) {
    digit <- grepl("[0-9]", chars)
    gap <- cumsum(!digit) + 1L
    out <- integer(sum(!digit) + 1L)
    out[gap[digit]] <- as.integer(chars[digit])
    out
  })
  # Index by character sequence so matching code can look up only the substrings of the word.
  patterns <- list2env(stats::setNames(values, keys), hash = TRUE)
  list(patterns = patterns, max.length = max(c(0L, nchar(keys))), left.min = left.min, right.min = right.min)
}

# Return the positions after which a word may be hyphenated, counted in characters from its start.
.hyphenationPoints <- function(word, hyphenation) {
  word <- tolower(word)
  size <- nchar(word)
  if (size < 2L) return(integer())
  # Literal dots represent word edges in the patterns, so pad the word before matching.
  chars <- strsplit(paste0(".", word, "."), "", fixed = TRUE)[[1L]]
  n <- length(chars)
  values <- integer(n + 1L)
  # Try each substring up to the longest pattern. Align any match's gap weights with the padded word
  # and keep the maximum at each gap so that a stronger weight overrides a weaker one.
  for (i in seq_len(n)) {
    for (j in i:min(n, i + hyphenation$max.length - 1L)) {
      found <- hyphenation$patterns[[paste(chars[i:j], collapse = "")]]
      if (!is.null(found)) {
        at <- i + seq_along(found) - 1L
        values[at] <- pmax(values[at], found)
      }
    }
  }
  # Gap k + 2 in the padded word follows letter k of the original word, because dot padding shifts
  # the letters by one and the gap array includes the leading edge. An odd maximum permits the break
  # if the fragments also meet the configured minimum lengths. An even weight blocks it.
  k <- seq_len(size - 1L)
  k[values[k + 2L] %% 2L == 1L & k >= hyphenation$left.min & size - k >= hyphenation$right.min]
}

# Patterns are read once per session and language. A missing file gives NULL, so pattern evidence is unknown.
.hyphenation.cache <- new.env(parent = emptyenv())
.loadHyphenation <- function(lang) {
  if (exists(lang, envir = .hyphenation.cache, inherits = FALSE)) return(get(lang, envir = .hyphenation.cache))
  # When sourcing from the project, find the file under inst. An installed package has it at its root.
  file <- file.path("inst", "dictionaries", paste0("hyph_", lang, ".dic"))
  if (!file.exists(file)) file <- system.file("dictionaries", paste0("hyph_", lang, ".dic"), package = "reflower")
  result <- if (nzchar(file) && file.exists(file)) {
    .parseHyphenation(readLines(file, encoding = "UTF-8", warn = FALSE))
  }
  assign(lang, result, envir = .hyphenation.cache)
  result
}

# Build the pattern check for one reflow call. It loads the patterns on first use and answers TRUE or FALSE for a
# break between two alphabetic fragments, or NA when the patterns are missing or the fragments are not letters.
.newReflowHyphenation <- function(lang) {
  hyphenation <- NULL
  loaded <- FALSE
  function(left, right) {
    if (!loaded) {
      loaded <<- TRUE
      hyphenation <<- .loadHyphenation(lang)
    }
    word <- paste0(left, right)
    # Test the whole joined spelling for Unicode letters and combining marks. Hyphens or other
    # punctuation make this pattern check inapplicable. The size of the left fragment locates the break.
    if (is.null(hyphenation) || !grepl("^[\\p{L}\\p{M}]+$", word, perl = TRUE)) return(NA)
    nchar(left) %in% .hyphenationPoints(word, hyphenation)
  }
}

# Settle a wrap with the complete word that ALTO OCR metadata records for a hyphenated word part (SUBS_CONTENT).
# Compare it with the joined and the hyphenated spellings of the fragments around the wrap, ignoring case.
.altoDecision <- function(left, right, word) {
  # Remove only the final hyphen for the comparison, so any earlier ones remain part of the word.
  visible <- grepl("[-\u2010\u2011\u00ad]$", left, perl = TRUE)
  stem <- sub("[-\u2010\u2011\u00ad]$", "", left, perl = TRUE)
  # The anchors ($ on the left, ^ on the right) limit the fragments to the words touching the wrap.
  # ALTO can describe words that contain digits, apostrophes or internal hyphens as well as letters.
  left.word <- regmatches(stem, regexpr("[\\p{L}\\p{M}\\p{N}'\u2019-]+$", stem, perl = TRUE))
  right.word <- regmatches(right, regexpr("^[\\p{L}\\p{M}\\p{N}'\u2019-]+", right, perl = TRUE))
  if (!length(left.word) || !length(right.word)) return(NULL)
  # A recognised ALTO spelling can join an unmarked split or settle whether a visible hyphen
  # belongs in the complete word. A mismatch leaves the decision to the other wrap rules.
  key <- tolower(word)
  choice <- if (key == tolower(paste0(left.word, right.word))) {
    if (visible) "drop" else "retain"
  } else if (visible && key == tolower(paste0(left.word, "-", right.word))) {
    "retain"
  }
  if (is.null(choice)) return(NULL)
  list(kind = if (visible) "hyphen" else "join", rule = "H_ALTO", choice = choice,
       alternative = if (visible) paste(setdiff(c("drop", "retain", "space"), choice), collapse = " | ") else "space",
       ambiguous = FALSE, evidence = paste0("ALTO SUBS_CONTENT=", word))
}
