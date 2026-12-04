#' Reflow hard-wrapped text into sentences
#'
#' Join physical lines within each paragraph, then split after terminal
#' punctuation before a capital letter or number. Abbreviation classes and
#' likely sentence starters help distinguish non-terminal periods.
#'
#' @param x Character vector of physical lines, or a string containing newlines.
#' @param abbreviations Editable abbreviation classes from [abbrevs()]. Use
#'   [learnAbbreviations()] to suggest forms for manual addition to a class.
#' @return A character vector of sentences, with one empty element between
#'   paragraphs. Whitespace is normalised; punctuation and case are retained.
#' @export
#'
#' @examples
#' data(prose)
#' reflow(prose[100:130])
#'
reflow <- function(x, abbreviations = abbrevs()) {
  if (!is.character(x) || anyNA(x)) stop("x must be character without NA.")
  if (!length(x)) return(character())

  # Normalise line endings and identify paragraphs separated by blank lines.
  text <- gsub("\r\n?", "\n", paste(enc2utf8(x), collapse = "\n"))
  paragraphs <- strsplit(text, "\n(?:\\h*\n)+", perl = TRUE)[[1L]]

  # Common sentence starters provide evidence against an abbreviation reading.
  starters <- c("I", "He", "She", "It", "We", "They", "You", "The", "This", "That", "These", "Those",
                "There", "Here", "Then", "However", "Nevertheless", "But", "And", "Moreover",
                "Therefore", "Thus", "Meanwhile", "Although", "When", "After", "Before", "If", "For",
                "In", "On", "At", "As", "A", "An", "What", "Who", "Why", "How", "Next", "Instead", "Finally")
  result <- character()

  for (p in paragraphs) {
    # Join physical lines and collapse consecutive whitespace.
    p <- trimws(gsub("[\\h\\v]+", " ", p, perl = TRUE))
    if (!nzchar(p)) next

    # Locate potential sentence endings, including trailing quotes and brackets.
    at <- gregexpr("[.!?]+[\\)\\]\\}\u201d\u2019\"']*(?=\\h+)", p, perl = TRUE)[[1L]]
    widths <- attr(at, "match.length")
    ends <- integer()

    if (at[1L] > 0L) {
      for (i in seq_along(at)) {
        end <- at[i] + widths[i] - 1L

        # Skip whitespace and opening quotes/brackets after the punctuation.
        after <- sub("^[\\h\u201c\u2018\"'(\\[\\{]+", "", substring(p, end + 1L), perl = TRUE)

        # A new sentence must begin with an uppercase letter or a number.
        if (!grepl("^[\\p{Lu}\\p{N}]", after, perl = TRUE)) next
        punct <- sub("[^.!?].*$", "", substring(p, at[i], end))

        # Single periods require additional abbreviation checks.
        if (punct == ".") {
          before <- substr(p, 1L, at[i] - 1L)

          # Extract the preceding word, including internally dotted abbreviations.
          word <- regmatches(before, regexpr(
            "[\\p{L}\\p{M}\\p{N}]+(?:\\.[\\p{L}\\p{M}\\p{N}]+)*$", before, perl = TRUE))
          if (!length(word)) word <- ""
          low.word <- tolower(word)

          # Check whether the following word is a likely sentence starter.
          next.word <- sub("[^\\p{L}\\p{N}].*$", "", after, perl = TRUE)
          is.starter <- next.word %in% starters

          # Titles normally introduce names, including the initials I and A.
          if (low.word %in% abbreviations$title) {
            if (!is.starter || next.word %in% c("I", "A")) next

            # Reference abbreviations normally introduce identifiers or numbers.
          } else if (low.word %in% abbreviations$reference) {
            if (!is.starter) next

            # Connective abbreviations rarely terminate sentences; allow exceptions.
          } else if (low.word %in% abbreviations$connective) {
            if (!is.starter || !low.word %in% c("al", "vs", "v")) next

            # Flexible abbreviations, initials and dotted acronyms are context-dependent.
          } else if (low.word %in% abbreviations$flexible ||
                     grepl("^\\p{Lu}$|^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)) {
            if (!is.starter && !(end > at[i] && grepl("^\\p{Lu}", after, perl = TRUE))) next
          }
        }

        # Record the candidate if none of the preceding rules rejected it.
        ends <- c(ends, end)
      }
    }

    # Include the paragraph ending and derive sentence start positions.
    ends <- c(ends, nchar(p))
    starts <- c(1L, utils::head(ends, -1L) + 1L)

    # Extract sentences and insert exactly one blank line between paragraphs.
    if (length(result)) result <- c(result, "")
    result <- c(result, trimws(substring(p, starts, ends)))
  }
  result
}
