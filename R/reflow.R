#' Reflow hard-wrapped text into sentences
#'
#' Join physical lines within each paragraph, then split after terminal
#' punctuation before a capital letter or number. A few common abbreviations
#' and initials are protected; other ambiguous periods need later refinement.
#'
#' @param x Character vector of physical lines, or a string containing newlines.
#' @return A character vector of sentences, with one empty element between
#'   paragraphs. Whitespace is normalised; punctuation and case are retained.
#' @export
#'
#' @examples
#' data()
#'
reflow <- function(x) {
  if (!is.character(x) || anyNA(x)) stop("x must be character without NA.")
  if (!length(x)) return(character())
  text <- gsub("\r\n?", "\n", paste(enc2utf8(x), collapse = "\n"))
  paragraphs <- strsplit(text, "\n(?:\\h*\n)+", perl = TRUE)[[1L]]
  titles <- c("mr", "mrs", "ms", "dr", "prof", "fig", "eq", "no")
  starters <- c("I", "He", "She", "It", "We", "They", "The", "This", "That", "Then")
  result <- character()

  for (p in paragraphs) {
    p <- trimws(gsub("[\\h\\v]+", " ", p, perl = TRUE))
    if (!nzchar(p)) next
    # Look beyond closing quotes/brackets, but require a following space.
    at <- gregexpr("[.!?]+[\\)\\]\\}\u201d\u2019\"']*(?=\\h+)",
                   p, perl = TRUE)[[1L]]
    widths <- attr(at, "match.length")
    ends <- integer()
    if (at[1L] > 0L) {
      for (i in seq_along(at)) {
        end <- at[i] + widths[i] - 1L
        after <- sub("^[\\h\u201c\u2018\"'(\\[\\{]+", "",
                     substring(p, end + 1L), perl = TRUE)
        if (!grepl("^[\\p{Lu}\\p{N}]", after, perl = TRUE)) next
        punct <- sub("[^.!?].*$", "", substring(p, at[i], end))
        if (punct == ".") {
          word <- sub(".*[^\\p{L}]", "", substr(p, 1L, at[i] - 1L), perl = TRUE)
          next_word <- sub("[^\\p{L}\\p{N}].*$", "", after, perl = TRUE)
          if (tolower(word) %in% titles) next
          if (grepl("^\\p{Lu}$", word, perl = TRUE) && !next_word %in% starters) next
        }
        ends <- c(ends, end)
      }
    }
    ends <- c(ends, nchar(p))
    starts <- c(1L, utils::head(ends, -1L) + 1L)
    if (length(result)) result <- c(result, "")
    result <- c(result, trimws(substring(p, starts, ends)))
  }
  result
}
