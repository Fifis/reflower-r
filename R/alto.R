#' Read physical lines from an ALTO OCR file
#'
#' ALTO (Analyzed Layout and Text Object) is the Library of Congress XML format for OCR output. Each `TextLine` holds
#' `String` elements and, at a hyphenated line end, an `HYP` element. A word broken across lines is marked with
#' `SUBS_TYPE="HypPart1"` and carries the complete word in `SUBS_CONTENT`, which is stronger evidence than any guess.
#' The returned lines can be passed to [reflow()], where the `H_ALTO` petal uses that evidence.
#'
#' @param x Path or URL of an ALTO XML file, or a string holding the XML. Requires the xml2 package.
#' @return A character vector with one element per `TextLine`, the words separated by single spaces and the
#'   hyphen of an `HYP` element appended. An empty element separates successive `TextBlock` elements. The attribute
#'   `alto.hyphens` is a data frame with the element number of each line that ends in a hyphenated word part
#'   (`line`) and its complete word (`subs.content`).
#' @examples
#' alto <- paste0('<alto xmlns="http://www.loc.gov/standards/alto/ns-v4#"><Layout><Page><PrintSpace><TextBlock>',
#'                '<TextLine><String CONTENT="The"/><SP/><String CONTENT="sun" SUBS_TYPE="HypPart1" ',
#'                'SUBS_CONTENT="sunflower"/><HYP CONTENT="-"/></TextLine><TextLine><String CONTENT="flower" ',
#'                'SUBS_TYPE="HypPart2" SUBS_CONTENT="sunflower"/><SP/><String CONTENT="bowed."/></TextLine>',
#'                '</TextBlock></PrintSpace></Page></Layout></alto>')
#' if (requireNamespace("xml2", quietly = TRUE)) {
#'   lines <- readAlto(alto)
#'   lines
#'   reflow(lines, details = FALSE)
#' }
#' @export
readAlto <- function(x) {
  if (!requireNamespace("xml2", quietly = TRUE)) stop("Package 'xml2' is required to read ALTO files.")
  if (!is.character(x) || length(x) != 1L || is.na(x)) stop("x must be a single path, URL or XML string.")
  doc <- xml2::read_xml(x)

  # ALTO versions use different XML namespace names. In XPath, local-name() matches the tag part alone,
  # and //* searches the document for matching blocks regardless of the path from the root.
  blocks <- xml2::xml_find_all(doc, "//*[local-name()='TextBlock']")
  lines <- character()
  hyphen.lines <- integer()
  hyphen.words <- character()
  for (b in seq_along(blocks)) {
    # A blank line marks each block break. Keep the blocks and lines in the order supplied by the XML.
    if (b > 1L) lines <- c(lines, "")
    for (line in xml2::xml_find_all(blocks[[b]], ".//*[local-name()='TextLine']")) {
      # The XPath ./* selects direct children of the line. Join String contents with single spaces to represent
      # ALTO's SP elements. Append the last HYP as the printed hyphen, treating an OCR not sign as a hyphen.
      items <- xml2::xml_find_all(line, "./*[local-name()='String' or local-name()='HYP']")
      kinds <- xml2::xml_name(items)
      content <- xml2::xml_attr(items, "CONTENT")
      text <- paste(content[kinds == "String"], collapse = " ")
      hyp <- content[kinds == "HYP"]
      if (length(hyp)) text <- paste0(text, gsub("\u00ac", "-", hyp[length(hyp)], fixed = TRUE))
      lines <- c(lines, text)

      # HypPart1 on the final word identifies a wrap. Save its complete spelling alongside the output line
      # number, including any blank block separators, so reflow can compare it against the two adjacent fragments.
      words <- which(kinds == "String")
      if (length(words)) {
        last <- words[length(words)]
        subs <- xml2::xml_attr(items[[last]], "SUBS_CONTENT")
        if (identical(xml2::xml_attr(items[[last]], "SUBS_TYPE"), "HypPart1") && !is.na(subs)) {
          hyphen.lines <- c(hyphen.lines, length(lines))
          hyphen.words <- c(hyphen.words, subs)
        }
      }
    }
  }
  structure(lines, alto.hyphens = data.frame(line = hyphen.lines, subs.content = hyphen.words))
}
