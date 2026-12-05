#' Hard-wrap text to create test input with a known answer
#'
#' Break gold-standard text into physical lines, as a typesetter, a mail client or a scanner would. The result is
#' input for [reflow()] whose correct paragraphs, sentences and hyphens are known, so the reflow can be measured.
#'
#' @param x Character vector of gold text. Empty or whitespace-only elements separate paragraphs. Consecutive
#'   non-empty elements belong to the same paragraph and are joined with a space, so the one-sentence-per-line
#'   `text` returned by [reflow()] is valid input.
#' @param width Maximum line width in characters, including indentation. A vector is recycled over paragraphs,
#'   so `sample(30:100, n, replace = TRUE)` gives each of `n` paragraphs its own width.
#' @param justify `"ragged"` leaves single spaces between words. `"justified"` pads every line except the last
#'   line of a paragraph with extra spaces to fill the width.
#' @param hyphenate Probability, from 0 to 1, of breaking a word that does not fit on the line instead of moving
#'   it to the next line. A hyphenated compound breaks after an existing hyphen. Any other word breaks with an
#'   added discretionary hyphen, leaving at least two letters before the break and three after it.
#'   Draws use the random number generator, so call [set.seed()] for a reproducible result.
#' @param paragraphs `"blank"` separates paragraphs with an empty line. `"indent"` leaves no separator, so only
#'   the indentation in `indent` and `hanging` shows where a paragraph starts.
#' @param indent Indentation of the first line of each paragraph, in spaces.
#' @param hanging Indentation of the other lines of each paragraph, in spaces. A value above `indent` gives a
#'   hanging indent, as in a bibliography.
#' @param page.length Number of text lines per page, or 0 for no pages. Page markers do not count as text lines.
#' @param page.marker Character vector of lines inserted after each full page. A `%d` in a line is replaced by the
#'   page number, as in `c("", "Page %d", "")`. The default form feed is a page gap that [reflow()] can recognise
#'   with `paragraphs = "indent"`.
#' @return A character vector of physical lines, with two attributes that record the answer:
#'   \describe{
#'     \item{`paragraph.starts`}{Line numbers of the first line of each paragraph.}
#'     \item{`hyphens`}{Data frame of the line breaks made inside words, with the `line` and `column` of the
#'       hyphen at the end of the line, the complete `word`, and its `type`: `"discretionary"` for an added hyphen
#'       that a reflow should drop, or `"compound"` for an existing hyphen that it should retain.}
#'   }
#' @examples
#' gold <- c("The rose took the chair. The iris raised a point of order.", "",
#'           "The well-known daisy started afresh, rather unexpectedly.")
#' set.seed(1)
#' wrapped <- hardWrap(gold, width = 24, hyphenate = 1)
#' writeLines(wrapped)
#' attr(wrapped, "hyphens")
#' writeLines(reflow(wrapped, details = FALSE))
#'
#' # Indented paragraphs without blank lines, justified, with a running footer every four lines.
#' writeLines(hardWrap(gold, width = 30, justify = "justified", paragraphs = "indent", indent = 4,
#'                     page.length = 4, page.marker = c("", "- %d -", "")))
#' @export
hardWrap <- function(x, width = 72L, justify = c("ragged", "justified"), hyphenate = 0,
                     paragraphs = c("blank", "indent"), indent = 0L, hanging = 0L, page.length = 0L,
                     page.marker = "\f") {
  # 1. Validate the options. Widths must leave room for at least one character after the indentation.
  if (!is.character(x) || anyNA(x)) stop("x must be character without NA.")
  justify <- match.arg(justify)
  paragraphs <- match.arg(paragraphs)
  isCount <- function(v) is.numeric(v) && length(v) == 1L && is.finite(v) && v >= 0 && v == floor(v)
  if (!isCount(indent) || !isCount(hanging)) stop("indent and hanging must be non-negative whole numbers.")
  if (!is.numeric(width) || !length(width) || any(!is.finite(width)) || any(width != floor(width)) ||
      any(width <= max(indent, hanging))) {
    stop("width must contain whole numbers greater than both indent and hanging.")
  }
  if (!is.numeric(hyphenate) || length(hyphenate) != 1L || !is.finite(hyphenate) || hyphenate < 0 || hyphenate > 1) {
    stop("hyphenate must be a probability between 0 and 1.")
  }
  if (!isCount(page.length)) stop("page.length must be a non-negative whole number.")
  if (!is.character(page.marker) || !length(page.marker) || anyNA(page.marker)) {
    stop("page.marker must be a character vector without NA.")
  }

  # 2. Collect the words of each paragraph. Runs of blank elements form one separator. Within a paragraph,
  # \h and \v match horizontal and vertical whitespace, so any run of spaces, tabs or newlines splits words.
  blank <- !nzchar(trimws(x))
  paragraph.id <- cumsum(blank)[!blank]
  texts <- unname(vapply(split(x[!blank], paragraph.id), paste, character(1), collapse = " "))
  words.list <- lapply(texts, function(p) strsplit(trimws(p), "[\\h\\v]+", perl = TRUE)[[1L]])
  width <- rep_len(as.integer(width), length(words.list))

  # 3. Fill each paragraph greedily. Every body line keeps its paragraph, and a word broken at its end.
  body <- character()
  body.paragraph <- integer()
  body.word <- character()
  body.type <- character()
  for (k in seq_along(words.list)) {
    words <- words.list[[k]]
    # Keep the complete words for the answer, since a broken word is shortened to its remainder.
    whole <- words
    current <- character()
    first <- TRUE
    i <- 1L

    # Emit the words gathered so far as one line. Justify it unless it is the paragraph's last line.
    flush <- function(last, word = NA_character_, type = NA_character_) {
      margin <- if (first) indent else hanging
      line <- .hardWrapLine(current, width[k] - margin, justify == "justified" && !last)
      body <<- c(body, paste0(strrep(" ", margin), line))
      body.paragraph <<- c(body.paragraph, k)
      body.word <<- c(body.word, word)
      body.type <<- c(body.type, type)
      current <<- character()
      first <<- FALSE
    }

    while (i <= length(words)) {
      # The room left on the line, counting one space before the next word if the line is not empty.
      room <- width[k] - (if (first) indent else hanging)
      used <- if (length(current)) sum(nchar(current)) + length(current) else 0L
      if (used + nchar(words[i]) <= room) {
        current <- c(current, words[i])
        i <- i + 1L
        next
      }

      # The word does not fit. Try to break it across the lines, as a typesetter might.
      piece <- if (hyphenate > 0) .hardWrapBreak(words[i], room - used, hyphenate)
      if (!is.null(piece)) {
        current <- c(current, piece$left)
        flush(FALSE, whole[i], piece$type)
        words[i] <- piece$right
      } else if (length(current)) {
        flush(FALSE)
      } else {
        # A word longer than the whole line overflows on a line of its own.
        current <- words[i]
        i <- i + 1L
        flush(i > length(words))
      }
    }
    if (length(current)) flush(TRUE)
  }

  # 4. Assemble the output: separators between paragraphs, then page markers after every full page of text.
  # `origin` maps each output line back to its body line, so the answer can be expressed in output lines.
  starts <- !duplicated(body.paragraph)
  separated <- if (paragraphs == "blank") {
    unlist(lapply(seq_along(body), function(j) if (starts[j] && j > 1L) c(NA, j) else j))
  } else {
    seq_along(body)
  }
  output <- character()
  origin <- integer()
  text.lines <- 0L
  page <- 0L
  for (j in separated) {
    output <- c(output, if (is.na(j)) "" else body[j])
    origin <- c(origin, j)
    # Count blank separators as page lines too, since they occupy space on a printed page.
    text.lines <- text.lines + 1L
    if (page.length > 0L && text.lines == page.length) {
      page <- page + 1L
      # Replace %d by the page number. A marker without %d is used as it is.
      markers <- vapply(page.marker, function(m) if (grepl("%d", m, fixed = TRUE)) sprintf(m, page) else m,
                        character(1), USE.NAMES = FALSE)
      output <- c(output, markers)
      origin <- c(origin, rep(NA_integer_, length(markers)))
      text.lines <- 0L
    }
  }

  # 5. Record the answer: where each paragraph starts and where each word was broken.
  broken <- which(!is.na(body.type))
  line <- match(broken, origin)
  hyphens <- data.frame(line = line, column = nchar(output[line]), word = body.word[broken],
                        type = body.type[broken], stringsAsFactors = FALSE)
  structure(output, paragraph.starts = match(which(starts), origin), hyphens = hyphens)
}

# Join the words of one line, padding the gaps from the left to fill the width when justifying.
.hardWrapLine <- function(words, width, justify) {
  line <- paste(words, collapse = " ")
  gaps <- length(words) - 1L
  extra <- width - nchar(line)
  if (!justify || gaps < 1L || extra <= 0L) return(line)
  spaces <- rep(1L + extra %/% gaps, gaps) + (seq_len(gaps) <= extra %% gaps)
  paste0(c(rbind(words[-length(words)], strrep(" ", spaces)), words[length(words)]), collapse = "")
}

# Break a word that overflows the line, with the given probability, so that its first part fits in `room`.
# Return the two parts and the kind of break, or NULL to move the whole word to the next line.
.hardWrapBreak <- function(word, room, probability) {
  if (stats::runif(1L) >= probability) return(NULL)
  size <- nchar(word)

  # An existing hyphen between two letters marks a compound. Break after the last one that fits, keeping
  # at least two characters on each side. The look-behind and look-ahead require a letter on both sides.
  at <- gregexpr("(?<=\\p{L})-(?=\\p{L})", word, perl = TRUE)[[1L]]
  at <- at[at > 0L & at <= room & at >= 3L & size - at >= 2L]
  if (length(at)) {
    cut <- max(at)
    return(list(left = substr(word, 1L, cut), right = substr(word, cut + 1L, size), type = "compound"))
  }

  # Otherwise add a discretionary hyphen. Keep two letters before it and three after it, and break only
  # between two letters, so that punctuation, digits and existing hyphens stay with their neighbours.
  cut <- room - 1L
  if (grepl("-", word, fixed = TRUE) || cut < 2L || size - cut < 3L) return(NULL)
  pair <- substr(word, cut, cut + 1L)
  if (!grepl("^\\p{L}\\p{L}$", pair, perl = TRUE) || !grepl("^\\p{L}{2}", word, perl = TRUE)) return(NULL)
  list(left = paste0(substr(word, 1L, cut), "-"), right = substr(word, cut + 1L, size), type = "discretionary")
}
