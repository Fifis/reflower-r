#' Hard-wrapped literary prose
#'
#' The text of Jane Austen's novel *Pride and Prejudice* (1813), obtained from Project Gutenberg. The original physical line
#' breaks, blank lines, indentation and source notices are retained.
#'
#' @format A character vector with one element per physical line of the source text. Empty strings represent blank lines.
#'
#' @details
#' This data set provides a literary test corpus for evaluating text reflow, paragraph reconstruction, sentence boundary
#' detection and de-hyphenation.
#'
#' It contains dialogue, quotations, abbreviations, honorifics, punctuation, and sentences spanning multiple physical lines.
#'
#' @source
#' Jane Austen (1813). *Pride and Prejudice*. Project Gutenberg, ebook no. 1342.
#' \url{https://www.gutenberg.org/ebooks/1342}
#'
#' @seealso [technical], [newspaper_ocr]
#'
#' @examples
#' data(prose)
#' head(prose, 20)
#'
#' @keywords datasets
"prose"


#' Hard-wrapped technical documentation
#'
#' RFC 5322, *Internet Message Format*, published in October 2008. The original physical line breaks, blank lines, indentation,
#' page boundaries, and source notices are retained.
#'
#' @format A character vector with one element per physical line of the source document. Empty strings represent blank lines.
#'
#' @details
#' This data set provides a technical test corpus for evaluating text reflow and sentence boundary detection in documents
#' containing formal specifications and structured text.
#'
#' It includes section headings, numbered sections, abbreviations, technical terminology, formal grammar, protocol examples,
#' references, indentation, and page headers and footers.
#'
#' Not all lines constitute ordinary prose. Consequently, the dataset is also useful for evaluating the preservation of
#' non-prose structures during text reconstruction.
#'
#' @source
#' Resnick, P., Ed. (2008). *Internet Message Format*. RFC 5322. Internet Engineering Task Force.
#' \url{https://www.rfc-editor.org/rfc/rfc5322.txt}
#'
#' \doi{10.17487/RFC5322}
#'
#' @seealso [prose], [newspaper_ocr]
#'
#' @examples
#' data(technical)
#' head(technical, 20)
#'
#' @keywords datasets
"technical"


#' Historical newspaper OCR text
#'
#' Optical character recognition (OCR) text extracted from a digitised issue of a Topeka, Kansas, newspaper published on
#' 10 December 1919, obtained from the Library of Congress.
#'
#' @format A character vector with one element per physical line of the extracted OCR text. Empty strings represent blank
#'   lines, where present in the source.
#'
#' @details
#' This dataset provides a challenging historical test corpus for evaluating text reconstruction under imperfect optical
#' character recognition.
#'
#' Potential difficulties include:
#' \itemize{
#'   \item Incorrectly recognised characters and punctuation;
#'   \item Words split across physical lines;
#'   \item Missing or incorrectly recognised hyphens;
#'   \item Irregular line lengths and spacing;
#'   \item Historical spelling and typography;
#'   \item Newspaper headings and multi-column layout artefacts.
#' }
#'
#' The OCR text has not been manually corrected or linguistically normalised. It should not be regarded as a reliable
#' transcription or a gold-standard reference corpus.
#'
#' @source
#' Library of Congress, Chronicling America. Newspaper issue dated 10 December 1919.
#' Library of Congress Control Number: sn82016014.
#'
#' \url{https://www.loc.gov/resource/sn82016014/1919-12-10/ed-1/}
#'
#' @seealso [prose], [technical]
#'
#' @examples
#' data(newspaper_ocr)
#' head(newspaper_ocr, 20)
#'
#' @keywords datasets
"newspaper_ocr"
