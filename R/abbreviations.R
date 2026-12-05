# Month abbreviations are also used by the date rule in the sentence cascade.
.month.abbreviations <- c("jan", "feb", "mar", "apr", "jun", "jul", "aug", "sep", "sept", "oct", "nov", "dec")

#' Default English abbreviation classes
#'
#' The rule cascade treats titles, references, connectives, and flexible
#' abbreviations differently. Edit a returned copy to adapt segmentation to a
#' document. Forms are lowercase and omit their final period.
#'
#' @return A named list of character vectors: `title`, `reference`, `connective`, and `flexible`.
#' @examples
#' abbreviations <- abbrevs()
#' abbreviations$reference <- c(abbreviations$reference, "prop")
#' @export

abbrevs <- function() {
  list(
    title = c("mr", "mrs", "ms", "mx", "dr", "prof", "rev", "hon", "sr", "jr", "st", "gen", "col", "lt", "sgt", "capt", "rep", "sen", "gov", "pres", "fr", "br", "messrs", "mme", "mlle"),
    reference = c("fig", "figs", "eq", "eqs", "no", "nos", "vol", "vols", "pp", "p", "ch", "chap", "sec", "secs", "art", "arts", "ref", "refs", "tab", "ex", "app", "para", "pt", "pts", "line", "l", "ll"),
    connective = c("e.g", "i.e", "viz", "cf", "vs", "v", "sc", "et al", "al", "ca", "approx"),
    flexible = c("etc", "inc", "ltd", "corp", "co", "assn", "dept", "univ", "ave", "blvd", "rd", "misc", "est",
                 "a.m", "p.m", "u.s", "u.k", "u.s.a", "ph.d", "m.d", "b.c", "a.d", .month.abbreviations,
                 "mon", "tue", "wed", "thu", "fri", "sat", "sun", "in", "ft", "oz", "lb", "lbs", "min", "hr",
                 "hrs", "cm", "mm", "km", "m", "s", "sq", "cu")
  )
}

#' Suggest document-specific abbreviations
#'
#' Find short forms repeatedly followed by a period and a lowercase word within
#' an input line. Review the candidates before adding them to a class in
#' [abbrevs()]; the function does not assign classes or change [reflow()].
#'
#' @param x Character vector without missing values.
#' @param min.count Minimum number of qualifying occurrences.
#' @param min.ratio Minimum qualifying count divided by all occurrences of the word.
#' @return A data frame with `form`, `count`, `total` and `ratio`, sorted by
#'   decreasing count and ratio. Forms are lowercase without a final period.
#' @examples
#' candidates <- learnAbbreviations(rep("The prop. applies.", 3))
#' abbreviations <- abbrevs()
#' abbreviations$reference <- c(abbreviations$reference, candidates$form)
#' reflow("See Prop. 3. It follows.", abbreviations = abbreviations)
#' @export
learnAbbreviations <- function(x, min.count = 3L, min.ratio = 0.8) {
  if (!is.character(x) || anyNA(x)) stop("x must be character without NA.")
  stopifnot(is.numeric(min.count), length(min.count) == 1L,
            is.finite(min.count), min.count >= 1,
            is.numeric(min.ratio), length(min.ratio) == 1L,
            is.finite(min.ratio), min.ratio >= 0, min.ratio <= 1)

  # Count all word occurrences, regardless of surrounding punctuation.
  # Recognise Unicode letters and combining marks, including words
  # containing internal hyphens or apostrophes.
  tokens <- unlist(regmatches(x, gregexpr(
    "[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*",
    x, perl = TRUE)), use.names = FALSE)
  word.counts <- table(tolower(tokens))

  # Identify potential abbreviations: sequences of 1–6 letters,
  # followed by a period, horizontal whitespace and a lowercase letter.
  # The negative look-behind prevents matching the end of a longer word;
  # the positive look-ahead checks the context without consuming it.
  matches <- gregexpr("(?<![\\p{L}\\p{N}])[\\p{L}]{1,6}\\.(?=\\h+\\p{Ll})", x, perl = TRUE)

  # Normalise candidates by removing the final period and ignoring case.
  hits <- tolower(sub("\\.$", "", unlist(regmatches(x, matches), use.names = FALSE)))
  abbrev.counts <- table(hits)
  forms <- as.character(names(abbrev.counts))
  counts <- as.integer(abbrev.counts)
  totals <- as.integer(word.counts[forms])

  # Estimate how consistently each form behaves like an abbreviation rather than an ordinary word or a word ending a sentence.
  result <- data.frame(form = forms, count = counts, total = totals, ratio = counts / totals, stringsAsFactors = FALSE)

  # Require both sufficient absolute frequency and a sufficiently high
  # proportion of abbreviation-like occurrences to reduce false positives.
  result <- result[!is.na(result$ratio) & result$count >= min.count & result$ratio >= min.ratio, , drop = FALSE]

  # Rank candidates by supporting frequency, then by consistency.
  result[order(-result$count, -result$ratio), , drop = FALSE]
}
