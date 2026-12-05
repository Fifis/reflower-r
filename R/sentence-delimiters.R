# Pair opening and closing marks by type. An unmatched inner opener can be left behind when
# its enclosing closer arrives, so a stray OCR mark cannot obscure an otherwise complete span.
.sentenceDelimiterPairs <- function(positions, open.type, close.type) {
  opened <- integer(length(positions))
  opening.types <- integer(length(positions))
  starts <- ends <- integer(length(positions))
  depth <- count <- 0L

  for (i in seq_along(positions)) {
    # Search the active openers from the inside out. Closing pairs end in the order we encounter them.
    closed <- if (depth && !is.na(close.type[i])) {
      match(close.type[i], opening.types[seq.int(depth, 1L)])
    } else {
      NA_integer_
    }
    if (!is.na(closed)) {
      pair <- depth - closed + 1L
      count <- count + 1L
      starts[count] <- opened[pair]
      ends[count] <- positions[i]
      depth <- pair - 1L
    } else if (!is.na(open.type[i])) {
      depth <- depth + 1L
      opened[depth] <- positions[i]
      opening.types[depth] <- open.type[i]
    }
  }
  list(starts = starts[seq_len(count)], ends = ends[seq_len(count)])
}

# Detect balanced brackets and quotation marks. In-word apostrophes cannot open or close a quotation.
.sentenceDelimiters <- function(chars, protected) {
  bracket.opens <- c("(", "[", "{")
  bracket.closes <- c(")", "]", "}")
  quote.opens <- c("\u201c", "\u2018", '"', "'")
  quote.closes <- c("\u201d", "\u2019", '"', "'")
  marks <- c(bracket.opens, bracket.closes, quote.opens, quote.closes)
  positions <- which(chars %in% marks)
  # Quotation marks and brackets inside a URL, email or other protected token are literal.
  if (length(positions) && length(protected$starts)) {
    span <- findInterval(positions, protected$starts)
    positions <- positions[positions > c(0L, protected$ends)[span + 1L]]
  }
  marks <- chars[positions]
  brackets <- .sentenceDelimiterPairs(positions, match(marks, bracket.opens), match(marks, bracket.closes))

  # Adjacent Unicode letters, combining marks or numbers distinguish apostrophes in words from quotations.
  before <- c("", chars)[positions]
  after <- c(chars, "")[positions + 1L]
  word <- "^[\\p{L}\\p{M}\\p{N}]$"
  left.word <- grepl(word, before, perl = TRUE)
  right.word <- grepl(word, after, perl = TRUE)
  apostrophe <- marks %in% c("'", "\u2018", "\u2019") & left.word & right.word
  straight <- marks %in% c('"', "'")
  quote.open <- match(marks, quote.opens)
  quote.close <- match(marks, quote.closes)
  quote.open[apostrophe | (straight & left.word)] <- NA_integer_
  # A straight quote after a space and before a word most likely opens speech.
  quote.close[apostrophe | (straight & grepl("^\\h$", before, perl = TRUE) & right.word)] <- NA_integer_
  quotes <- .sentenceDelimiterPairs(positions, quote.open, quote.close)

  # Keep ordinary orphan closing marks usable at a boundary. A straight quote immediately before
  # a word can instead open the next sentence, unless it has an actual matching opener behind it.
  orphan <- !apostrophe & !positions %in% quotes$starts &
    (marks %in% quote.closes[1:2] | (straight & !right.word))
  list(brackets = brackets, quotes = quotes, quote.closers = c(quotes$ends, positions[orphan]))
}

# Count enclosing pairs using their opening and closing offsets, including nested pairs.
.insideSentenceDelimiters <- function(ends, pairs) {
  findInterval(ends, sort(pairs$starts)) > findInterval(ends, pairs$ends)
}

# Recognise three or four spaced full stops as one candidate. The look-ahead requires a space in
# the sequence. Ordinary runs of adjacent punctuation keep their full length.
.sentence.punctuation <- paste0("(?=\\.[.\\h]*\\h\\.)\\.(?:\\h*\\.){2,3}(?!\\.)[!?\u2026]*", "|[.!?\u2026]+")

# When only the paragraph ending is needed, find terminal punctuation and its attached closing marks
# or footnotes without discovering each interior candidate or pairing delimiters.
.terminalSentencePunctuation <- function(text) {
  suffix <- "[\\)\\]\\}\u201d\u2019\"'\u00b9\u00b2\u00b3\u2070\u2074-\u2079]*$"
  regexpr(paste0("(?:", .sentence.punctuation, ")", suffix), text, perl = TRUE)[1L]
}

# Locate punctuation first, then extend each candidate through attached closers and footnote digits.
.sentenceCandidates <- function(text, group.quotes = FALSE, protected = NULL) {
  runs <- gregexpr(.sentence.punctuation, text, perl = TRUE)[[1L]]
  found <- runs > 0L
  punct.ends <- as.integer((runs + attr(runs, "match.length") - 1L)[found])
  positions <- as.integer(runs[found])

  # Separate closures from opening quotation marks that may directly follow a lost OCR space.
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  delimiters <- .sentenceDelimiters(chars, protected)
  quote <- logical(length(chars))
  quote[delimiters$quote.closers] <- TRUE
  closer <- quote | chars %in% c(")", "]", "}")
  footnote <- grepl("^[\u00b9\u00b2\u00b3\u2070\u2074-\u2079]$", chars, perl = TRUE)
  attached <- closer | footnote

  # Keep exact character positions. The punctuation end excludes all closers and footnotes.
  ends <- punct.ends
  has.closer <- quote.closer <- rep(FALSE, length(positions))
  for (i in which(c(attached, FALSE)[punct.ends + 1L])) {
    end <- punct.ends[i]
    while (end < length(chars) && attached[end + 1L]) end <- end + 1L
    suffix <- seq.int(punct.ends[i] + 1L, end)
    ends[i] <- end
    has.closer[i] <- any(closer[suffix])
    quote.closer[i] <- any(quote[suffix])
  }

  list(positions = positions, ends = ends, punct.ends = punct.ends,
       closer = has.closer, quote.closer = quote.closer,
       bracket.inside = .insideSentenceDelimiters(ends, delimiters$brackets),
       quote.inside = group.quotes & .insideSentenceDelimiters(ends, delimiters$quotes))
}
