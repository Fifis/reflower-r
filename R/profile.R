#' Profile the physical line widths of hard-wrapped text
#'
#' Describe how the input was wrapped: the widths of lines inside paragraphs, their quantiles and most frequent
#' values, the lines that end in a hyphen, and where blank lines end paragraphs. The profile is descriptive and
#' decides nothing in [reflow()]: a short line can end a paragraph, but it can also hold dialogue, a heading, a
#' narrow column or simply precede a long word.
#'
#' @param x Character vector of physical lines, or a string containing newlines, as for [reflow()].
#' @return A list with:
#'   \describe{
#'     \item{`lines`}{Number of physical lines after embedded line breaks are expanded.}
#'     \item{`nonblank`}{Number of lines with visible characters.}
#'     \item{`paragraphs`, `paragraph.end.lines`}{Number of blank-separated paragraphs and the line number of the
#'       last line of each.}
#'     \item{`interior.lines`, `widths`}{Number of non-blank lines that are not the last line of their paragraph,
#'       and their widths in characters, with indentation but without trailing whitespace. Tabs count as one.}
#'     \item{`width.quantiles`}{Quantiles of `widths` at 0, 10, 25, 50, 75, 90 and 100 per cent, as observed widths.}
#'     \item{`modal.widths`}{Data frame of up to five most frequent widths (`width`, `count`), most frequent first.}
#'     \item{`line.end.hyphens`, `hyphen.lines`}{Number and line numbers of non-blank lines ending in a hyphen,
#'       a Unicode hyphen, a non-breaking hyphen or a soft hyphen.}
#'   }
#' @examples
#' indented <- c("    First paragraph is spread", "over two physical lines.", "",
#'               "    The next paragraph starts", "here. It ends here.")
#' profile <- wrapProfile(indented)
#' profile$widths
#' profile$paragraph.end.lines
#' wrapProfile(prose[1:200])$modal.widths
#' @export
wrapProfile <- function(x) {
  if (!is.character(x) || anyNA(x)) stop("x must be character without NA.")

  # Expand embedded line breaks as reflow() does, so that line numbers agree with its audit.
  text <- gsub("\r\n?", "\n", paste(enc2utf8(x), collapse = "\n"))
  lines <- if (nzchar(text)) strsplit(text, "\n", fixed = TRUE)[[1L]] else character()

  # A line is blank when it holds only horizontal or vertical whitespace (\h, \v), which includes form feeds.
  blank <- grepl("^[\\h\\v]*$", lines, perl = TRUE)
  nonblank <- which(!blank)

  # A non-blank line ends a paragraph when the next line is blank or absent. The others are interior lines,
  # whose widths show where the wrapping tool broke the text.
  ends <- nonblank[!(nonblank + 1L) %in% nonblank]
  interior <- setdiff(nonblank, ends)
  trimmed <- sub("[\\h\\v]+$", "", lines, perl = TRUE)
  widths <- nchar(trimmed[interior])

  # Type 1 quantiles return observed widths. An empty set of widths gives missing quantiles.
  quantiles <- stats::quantile(as.numeric(widths), c(0, 0.1, 0.25, 0.5, 0.75, 0.9, 1), type = 1, names = TRUE)

  # Rank the widths by frequency; among equally frequent widths, the wider comes first.
  frequency <- table(widths)
  modal <- data.frame(width = as.integer(names(frequency)), count = as.integer(frequency))
  modal <- utils::head(modal[order(-modal$count, -modal$width), , drop = FALSE], 5L)
  rownames(modal) <- NULL

  # The character class matches four hyphen glyphs: ASCII hyphen, Unicode hyphen (U+2010), non-breaking hyphen
  # (U+2011) and soft hyphen (U+00AD). The $ anchor checks the line ending after trailing whitespace is removed.
  hyphen.lines <- nonblank[grepl("[-\u2010\u2011\u00ad]$", trimmed[nonblank], perl = TRUE)]

  list(lines = length(lines), nonblank = length(nonblank), paragraphs = length(ends), paragraph.end.lines = ends,
       interior.lines = length(interior), widths = widths, width.quantiles = quantiles, modal.widths = modal,
       line.end.hyphens = length(hyphen.lines), hyphen.lines = hyphen.lines)
}
