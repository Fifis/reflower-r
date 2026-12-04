#' Reflow hard-wrapped text into sentences
#'
#' Join physical lines within each paragraph, then split after terminal
#' punctuation before a capital letter or number. Abbreviation classes and
#' likely sentence starters help distinguish non-terminal periods.
#'
#' @param x Character vector of physical lines, or a string containing newlines.
#' @param abbreviations Editable abbreviation classes from [abbrevs()]. Use
#'   [learnAbbreviations()] to suggest forms for manual addition to a class.
#' @param lang Dictionary language. `UK`, `GB` and `EN` select British English; `USA` selects American English.
#'   Only the first supplied value is used. Dictionaries are loaded only for wrapped words that need checking.
#' @param mark Add a review marker at ambiguous hyphen joins?
#' @param marker Non-empty, single-line character string inserted literally when `mark = TRUE`.
#' @details At a physical wrap, remove the hyphen when the joined word is recognised and either fragment is rejected.
#'   Otherwise retain it and fuse the lines. Two recognised fragments with an unrecognised joined form are retained
#'   as a compound; other unresolved cases receive a marker if requested. Suspended forms keep their separating space.
#'   Inline hyphens and paragraph boundaries are preserved. Markers are inserted after sentence analysis.
#' @return A character vector of sentences, with one empty element between
#'   paragraphs. Whitespace is normalised; punctuation and case are retained.
#' @export
#'
#' @examples
#' data(prose)
#' reflow(prose[100:130])
#'
reflow <- function(x, abbreviations = abbrevs(), lang = c("UK", "GB", "USA", "EN"),
                   mark = FALSE, marker = "!CHECK!") {

  # --- 1. Validate arguments and initialise -----------------------------------

  if (!is.character(x) || anyNA(x)) stop("x must be character without NA.")
  lang <- lang[1L]
  if (!is.character(lang) || length(lang) != 1L || is.na(lang) || !lang %in% c("UK", "GB", "USA", "EN")) {
    stop("lang must be UK, GB, USA or EN.")
  }

  # Translate language aliases into Hunspell dictionary names.
  lang <- if (lang == "USA") "en_US" else "en_GB"
  if (!is.logical(mark) || length(mark) != 1L || is.na(mark)) stop("mark must be TRUE or FALSE.")
  if (!is.character(marker) || length(marker) != 1L || is.na(marker) || !nzchar(marker) || grepl("[\r\n]", marker)) {
    stop("marker must be a nonempty, single-line character string.")
  }
  marker <- enc2utf8(marker)
  if (!length(x)) return(character())

  # Defer dictionary loading until the first hyphenated word needs checking.
  dictionary <- NULL

  # --- 2. Identify paragraphs ------------------------------------------------

  # Normalise line endings and split at one or more blank lines.
  text <- gsub("\r\n?", "\n", paste(enc2utf8(x), collapse = "\n"))
  paragraphs <- strsplit(text, "\n(?:\\h*\n)+", perl = TRUE)[[1L]]

  # Likely sentence starters help distinguish terminal periods from abbreviations.
  starters <- c("I", "He", "She", "It", "We", "They", "You", "The", "This", "That", "These", "Those",
                "There", "Here", "Then", "However", "Nevertheless", "But", "And", "Moreover",
                "Therefore", "Thus", "Meanwhile", "Although", "When", "After", "Before", "If", "For",
                "In", "On", "At", "As", "A", "An", "What", "Who", "Why", "How", "Next", "Instead", "Finally")
  result <- character()

  for (p in paragraphs) {

    # --- 3. Reconstruct the paragraph ----------------------------------------

    # Normalise whitespace within physical lines, preserving their boundaries.
    lines <- strsplit(p, "\n", fixed = TRUE)[[1L]]
    lines <- trimws(gsub("[\\h\\v]+", " ", lines, perl = TRUE))
    lines <- lines[nzchar(lines)]
    if (!length(lines)) next

    # Build the reconstructed paragraph incrementally in p.
    p <- lines[1L]

    # Store character offsets of ambiguous joins for later marker insertion.
    mark.positions <- integer()

    # Fast path: no line-ending hyphens need to be resolved.
    if (!any(grepl("[-\u2010\u2011\u00ad]$", utils::head(lines, -1L), perl = TRUE))) {
      p <- paste(lines, collapse = " ")
    } else {

      # --- 4. Resolve hyphens at physical line boundaries ---------------------

      for (j in 2:length(lines)) {
        right <- lines[j]

        # By default, replace a physical line break with a space.
        join <- " "
        hyphen <- substr(p, nchar(p), nchar(p))

        # Recognise ASCII, Unicode, non-breaking and soft hyphens.
        if (hyphen %in% c("-", "\u2010", "\u2011", "\u00ad")) {

          # Extract word fragments immediately before and after the line break.
          # Allow internal hyphens, apostrophes and Unicode combining marks.
          left.match <- regexpr("[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*[-\u2010\u2011\u00ad]$",
                                p, perl = TRUE)
          right.match <- regexpr("^[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*", right, perl = TRUE)

          # Treat the join as ambiguous until a rule establishes otherwise.
          ambiguous <- TRUE

          if (left.match[1L] > 0L && right.match[1L] > 0L) {
            left.word <- regmatches(p, left.match)
            left.word <- substr(left.word, 1L, nchar(left.word) - 1L)
            right.word <- regmatches(right, right.match)

            # A soft hyphen explicitly indicates discretionary word breaking.
            if (hyphen == "\u00ad") {
              p <- substr(p, 1L, nchar(p) - 1L)
              join <- ""
              ambiguous <- FALSE

              # Preserve a non-breaking hyphen, but flag the unexpected line break.
            } else if (hyphen == "\u2011") {
              join <- ""

            } else {
              # Load the dictionary once, on demand, and reuse it across paragraphs.
              if (is.null(dictionary)) dictionary <- .loadDictionary(lang)

              # Test three spellings: the fused word, the left fragment and the right fragment.
              known <- dictionary(c(paste0(left.word, right.word), left.word, right.word))

              # Recognised fused word with at least one invalid fragment:
              # probably discretionary hyphenation, e.g. international-isation.
              if (known[1L] && !all(known[-1L])) {
                p <- substr(p, 1L, nchar(p) - 1L)
                join <- ""
                ambiguous <- FALSE

                # Possible suspended compound, e.g. "first- and second-order".
                # Preserve both the hyphen and the intervening space.
              } else if (tolower(right.word) %in% c("and", "or", "to", "but") &&
                         (known[2L] || nchar(left.word) > 1L)) {
                join <- " "

              } else {
                # Retain the hyphen and fuse the lines.
                # A compound is considered unambiguous only when both fragments
                # are recognised but their unhyphenated combination is not.
                join <- ""
                ambiguous <- known[1L] || !all(known[-1L])
              }
            }
          }

          # Record the join position without inserting the marker into the text yet.
          if (mark && ambiguous) mark.positions <- c(mark.positions, nchar(p))
        }

        # Append the next physical line using the selected joining strategy.
        p <- paste0(p, join, right)
      }
    }

    # Never attempt to reconstruct a hyphenated word across paragraph boundaries.
    if (mark && grepl("[-\u2010\u2011\u00ad]$", p, perl = TRUE)) mark.positions <- c(mark.positions, nchar(p))

    # --- 5. Identify candidate sentence boundaries ----------------------------

    # Find terminal punctuation, including trailing quotes and brackets.
    at <- gregexpr("[.!?]+[\\)\\]\\}\u201d\u2019\"']*(?=\\h+)", p, perl = TRUE)[[1L]]
    widths <- attr(at, "match.length")

    # Store character offsets of accepted sentence endings.
    ends <- integer()

    # gregexpr() returns -1 when no candidate is found.
    if (at[1L] > 0L) {
      for (i in seq_along(at)) {
        end <- at[i] + widths[i] - 1L

        # Inspect the following text, ignoring whitespace and opening punctuation.
        after <- sub("^[\\h\u201c\u2018\"'(\\[\\{]+", "", substring(p, end + 1L), perl = TRUE)

        # Require a capital letter or number at the proposed sentence beginning.
        if (!grepl("^[\\p{Lu}\\p{N}]", after, perl = TRUE)) next

        # Isolate the punctuation itself, excluding closing quotes and brackets.
        punct <- sub("[^.!?].*$", "", substring(p, at[i], end))

        # --- 6. Reject non-terminal periods ----------------------------------

        # Only single periods require abbreviation-specific analysis.
        if (punct == ".") {
          before <- substr(p, 1L, at[i] - 1L)

          # Extract the preceding word, including dotted forms such as U.S.A.
          word <- regmatches(before, regexpr("[\\p{L}\\p{M}\\p{N}]+(?:\\.[\\p{L}\\p{M}\\p{N}]+)*$",
                                             before, perl = TRUE))
          if (!length(word)) word <- ""
          low.word <- tolower(word)

          # Inspect the following word for evidence of a new sentence.
          next.word <- sub("[^\\p{L}\\p{N}].*$", "", after, perl = TRUE)
          is.starter <- next.word %in% starters

          # Titles normally introduce names: Dr. Smith, Prof. A. Jones.
          if (low.word %in% abbreviations$title) {
            if (!is.starter || next.word %in% c("I", "A")) next

            # References normally introduce identifiers: Fig. 3, Sec. IV.
          } else if (low.word %in% abbreviations$reference) {
            if (!is.starter) next

            # Connectives normally continue a sentence; al., vs. and v. may end one.
          } else if (low.word %in% abbreviations$connective) {
            if (!is.starter || !low.word %in% c("al", "vs", "v")) next

            # Flexible abbreviations, initials and dotted acronyms need context.
            # Accept a likely sentence starter or a closing quote/bracket before a capital.
          } else if (low.word %in% abbreviations$flexible ||
                     grepl("^\\p{Lu}$|^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)) {
            if (!is.starter && !(end > at[i] && grepl("^\\p{Lu}", after, perl = TRUE))) next
          }
        }

        # Accept the boundary if none of the preceding rules rejected it.
        ends <- c(ends, end)
      }
    }

    # --- 7. Extract sentences and render ambiguity markers --------------------

    # Include the paragraph ending, even without terminal punctuation.
    ends <- c(ends, nchar(p))

    # Each sentence begins immediately after the preceding sentence ends.
    starts <- c(1L, utils::head(ends, -1L) + 1L)

    # Separate output paragraphs by exactly one empty string.
    if (length(result)) result <- c(result, "")
    sentences <- trimws(substring(p, starts, ends))

    # Insert markers only now, so they cannot interfere with sentence detection.
    if (mark && length(mark.positions)) sentences <- .markOutput(p, ends, mark.positions, marker)

    result <- c(result, sentences)
  }
  result
}

