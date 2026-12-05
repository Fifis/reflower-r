# Recognise a bare DOI alongside URLs and email addresses. A registrant code has four to nine digits
# after 10., followed by a slash and an identifier. The look-behind avoids starting within another token.
.sentence.doi.pattern <- "(?<![\\p{L}\\p{M}\\p{N}_.])10\\.[0-9]{4,9}/[a-z0-9][-._;()/:+%a-z0-9]*"

# Decimal points can sit between numerals or introduce a fraction such as .5.
.sentenceDecimalPoint <- function(candidate) {
  # Require a numeral immediately after the period. A leading decimal can follow a space, bracket,
  # sign or equals sign. With no preceding character, the fraction starts the paragraph.
  !candidate$closer && grepl("^\\p{N}", candidate$tail.text, perl = TRUE) &&
    grepl("^[\\p{N}\\h(\\[\\{=+\\-\u2212]?$", candidate$preceding, perl = TRUE)
}

# Keep a physical line's leading number or outline label with the words it introduces.
.sentenceListLabel <- function(candidate, pos, map.line) {
  if (candidate$gap == 0L || candidate$closer || !(candidate$upper || candidate$lower)) return(FALSE)

  # A label contains a run of numerals and can have more runs separated by full stops, as in 1.2.
  if (!grepl("^\\p{N}+(?:\\.\\p{N}+)*$", candidate$word, perl = TRUE)) return(FALSE)

  # The source map distinguishes a leading label from a number at the end of prose on the same line.
  # A space inserted at a physical join has no source line.
  start <- pos - nchar(candidate$word)
  line <- map.line[pos]
  map.line[start] == line && (start == 1L || is.na(map.line[start - 1L]) || map.line[start - 1L] != line)
}
