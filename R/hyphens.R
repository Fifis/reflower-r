# Decide what to do with a visible wrap hyphen. The join stage applies the choice and records its position.
.reflowHyphen <- function(left, right, lookup) {
  # A fragment starts with a run of Unicode letters (\p{L}) and combining marks (\p{M}). It can include more
  # such runs separated by a hyphen or apostrophe. Require the left fragment to end at the visible wrap hyphen
  # and the right fragment to begin at the very start of the next line.
  fragment <- "[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*"
  left.match <- regexpr(paste0(fragment, "[-\u2010\u2011\u00ad]$"), left, perl = TRUE)
  right.match <- regexpr(paste0("^", fragment), right, perl = TRUE)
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

  # Compare the fused spelling with the two fragments. Future checks such as document attestations can provide
  # stronger evidence here before the fallback that preserves an unresolved hyphen.
  fused <- paste0(left.word, right.word)
  known <- lookup(c(fused, left.word, right.word))
  both.fragments <- all(known[-1L])
  evidence <- paste0(evidence, "; joined=", fused, "; known(joined/left/right)=", paste(known, collapse = "/"))
  if (known[1L] && !both.fragments) {
    return(list(rule = "H_JOIN_FRAGMENT", choice = "drop", ambiguous = FALSE, evidence = evidence))
  }

  # Suspended compounds keep their separating space, as in first- and second-order.
  if (tolower(right.word) %in% c("and", "or", "to", "but") && (known[2L] || nchar(left.word) > 1L)) {
    return(list(rule = "H_SUSPENDED", choice = "space", ambiguous = TRUE, evidence = evidence))
  }

  ambiguous <- known[1L] || !both.fragments
  rule <- if (!ambiguous) "H_COMPOUND" else if (known[1L]) "H_BOTH_PLAUSIBLE" else "H_UNKNOWN"
  list(rule = rule, choice = "retain", ambiguous = ambiguous, evidence = evidence)
}
