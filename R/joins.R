# A line of a list keeps its own output line only when it is short. Longer unpunctuated lines are more often prose.
.list.line.words <- 6L

# Reconstruct one non-empty paragraph and keep a source position for each character.
# `support` passes extra spelling evidence to the hyphen rules, and `alto` is a data frame of ALTO metadata with the
# physical `line` of a hyphenated word part and the complete word (`subs.content`). `flowed` is NULL for ordinary
# text or a list with `delsp` for format=flowed text.
.reflowJoins <- function(physical, lines, ids, tab.width, lookup, record, can.repair.unmarked, count.intact, petals,
                         support = list(), alto = NULL, flowed = NULL) {
  # The map uses the original lines for columns and the normalised lines for character widths.
  columns <- lapply(physical, .reflowColumns)
  widths <- nchar(lines)
  layout.ends <- integer()
  review.positions <- integer()

  # Screen each physical boundary before assembling the paragraph. Index i compares line i with line i + 1.
  left.lines <- utils::head(lines, -1L)
  right.lines <- lines[-1L]
  # Match a trailing hyphen or dash once. A paragraph-final hyphen flag requires no wrap classification.
  visible.wrap <- grepl("[-\u2010\u2011\u00ad\u2013\u2014]$", left.lines, perl = TRUE)
  wrap.petals <- startsWith(names(petals), "H_") & names(petals) != "H_ORPHAN"
  hyphen.wrap <- any(petals[wrap.petals]) & visible.wrap

  # Punctuation can attach before the listed closing characters or after an opening bracket. Matching both
  # regexes at the line edges keeps this repair local to the wrap. Visible hyphens and dashes have their own rules.
  punct.wrap <- petals[["J_PUNCT"]] & !visible.wrap & (grepl("^[,;:!?%)\\]}]", right.lines, perl = TRUE) |
    grepl("[(\\[{]$", left.lines, perl = TRUE))

  # An unmarked word split can have a Unicode letter or mark on the left and at least two on the right,
  # with a lowercase first letter (\p{Ll}). The full checks run only after reconstruction reaches the wrap.
  check.unmarked <- petals[["J_UNMARKED_WORD"]] && can.repair.unmarked()
  unmarked.wrap <- check.unmarked & grepl("[\\p{L}\\p{M}]$", left.lines, perl = TRUE) &
    grepl("^\\p{Ll}[\\p{L}\\p{M}]", right.lines, perl = TRUE)
  layout.hints <- if (petals[["J_JOHNFLUX"]] && length(left.lines)) {
    .reflowLayoutHints(physical, left.lines, right.lines, tab.width)
  } else {
    rep.int("", length(left.lines))
  }

  # A paragraph of several short lines with no sentence-ending punctuation anywhere is more likely a list, a
  # table or a run of headings than wrapped prose, so each line keeps its own output line. The regex finds a full
  # stop, question or exclamation mark or ellipsis, optionally followed by closing quotes or brackets, and then
  # whitespace or the end of the line. Normalised lines hold single spaces, so a split at spaces counts words.
  terminal.pattern <- "[.!?\u2026][\u201d\u2019\"')\\]}]*(?:\\h|$)"
  list.lines <- petals[["J_LIST_LINES"]] && length(lines) >= 2L && !any(grepl(terminal.pattern, lines, perl = TRUE)) &&
    all(lengths(strsplit(lines, " ", fixed = TRUE)) <= .list.line.words)
  list.evidence <- paste0(length(lines), " physical lines, none with terminal punctuation, each with at most ",
                          .list.line.words, " words")
  # List items are whole lines, so a wrap inside a list never repairs a word or attaches punctuation.
  punct.wrap <- punct.wrap & !list.lines
  unmarked.wrap <- unmarked.wrap & !list.lines

  # Match the original physical line on the left of each wrap to ALTO's line numbers. The paragraph's
  # local indices can differ from those numbers. With no matching row, match() supplies NA.
  alto.words <- if (petals[["H_ALTO"]] && !is.null(alto) && length(left.lines)) {
    alto$subs.content[match(utils::head(ids, -1L), alto$line)]
  } else {
    rep.int(NA_character_, length(left.lines))
  }

  # For format=flowed paragraphs, use the sender's soft breaks to join the normalised lines. Clear each
  # previously computed repair or layout hint so these joins cannot be mistaken for OCR or printing breaks.
  soft <- !is.null(flowed) && petals[["J_FLOWED"]]
  if (soft) {
    hyphen.wrap[] <- FALSE
    punct.wrap[] <- FALSE
    unmarked.wrap[] <- FALSE
    list.lines <- FALSE
    layout.hints[] <- ""
    alto.words[] <- NA_character_
  }
  # With DelSp=yes, the final space was a wrap marker. Use the per-wrap path to join without adding it back.
  delsp.wrap <- soft && isTRUE(flowed$delsp) && length(left.lines) > 0L

  if (!list.lines && !delsp.wrap &&
      !any(hyphen.wrap | punct.wrap | unmarked.wrap | nzchar(layout.hints) | !is.na(alto.words))) {
    # Ordinary joins can be assembled in one operation, with no source coordinates for the inserted spaces.
    p <- paste(lines, collapse = " ")
    map.line <- unlist(lapply(seq_along(lines), function(j) {
      c(if (j > 1L) NA_integer_, rep.int(ids[j], widths[j]))
    }), use.names = FALSE)
    map.column <- unlist(lapply(seq_along(lines), function(j) {
      c(if (j > 1L) NA_integer_, columns[[j]])
    }), use.names = FALSE)
  } else {
    p <- lines[1L]
    map.line <- rep.int(ids[1L], widths[1L])
    map.column <- columns[[1L]]

    for (wrap in seq_along(left.lines)) {
      j <- wrap + 1L
      right <- lines[j]
      layout.hint <- layout.hints[wrap]

      # Use the reconstructed left side so earlier repairs contribute to the current fragment.
      # Try the ALTO spelling first. If it does not fit the two fragments, try the visible-wrap rules
      # before punctuation and unmarked word repairs.
      decision <- if (!is.na(alto.words[wrap])) .altoDecision(p, right, alto.words[wrap])
      if (!is.null(decision)) {
        # ALTO has settled how to fuse the fragments and whether to keep the printed hyphen.
      } else if (delsp.wrap) {
        # A retain choice here means the source fragments touch, with no inserted separator.
        decision <- list(kind = "join", rule = "J_FLOWED", choice = "retain", alternative = "space", ambiguous = FALSE,
                         evidence = "format=flowed soft break; DelSp=yes")
      } else if (hyphen.wrap[wrap]) {
        decision <- .reflowHyphen(p, right, lookup, count.intact, petals, support)
        if (!is.null(decision)) {
          decision$kind <- "hyphen"
          decision$alternative <- paste(setdiff(c("drop", "retain", "space"), decision$choice), collapse = " | ")
        }
      } else if (punct.wrap[wrap]) {
        decision <- list(kind = "join", rule = "J_PUNCT", choice = "retain", alternative = "space",
                         ambiguous = TRUE, evidence = "Punctuation at physical line boundary")
      } else if (unmarked.wrap[wrap] && can.repair.unmarked()) {
        decision <- .reflowUnmarkedJoin(p, right, lookup, count.intact, petals)
      }

      # Save the source position and context before any change at this join.
      if (!is.null(decision) || nzchar(layout.hint) || list.lines) {
        source.line <- ids[wrap]
        source.column <- utils::tail(columns[[wrap]], 1L)
        context <- paste0(substr(p, max(1L, nchar(p) - 64L), nchar(p)), " \u23ce ", substr(right, 1L, 65L))
      }

      # Apply the decision once the audit has captured the original location. If a hyphen drops from the
      # text, drop the corresponding last entry from both coordinate maps before appending the next line.
      join <- " "
      if (!is.null(decision)) {
        # The audit returns the choice to apply, which differs from the rule's choice only under an override.
        decision$choice <- record(source.line, source.column, decision$kind, decision$rule, decision$choice,
                                  decision$alternative, decision$ambiguous, decision$evidence, context)
        if (decision$choice == "drop") {
          p <- substr(p, 1L, nchar(p) - 1L)
          map.line <- utils::head(map.line, -1L)
          map.column <- utils::head(map.column, -1L)
        }
        if (decision$choice != "space") join <- ""
        if (decision$ambiguous) review.positions <- c(review.positions, nchar(p))
      }

      # In a list, each retained space at a wrap becomes an output line break, unless an override keeps the lines
      # together. The list decision replaces a weaker layout hint at the same wrap, so each position has one
      # layout record in the audit.
      if (nzchar(join) && list.lines) {
        split <- record(source.line, source.column, "layout", "J_LIST_LINES", "split", "keep", TRUE, list.evidence,
                        context) == "split"
        if (split) layout.ends <- c(layout.ends, nchar(p))
        review.positions <- c(review.positions, nchar(p))
        layout.hint <- ""
      }

      # Only the splitting refinement turns a hint into a boundary, and only at a retained space.
      if (nzchar(join) && nzchar(layout.hint)) {
        force <- petals[["J_JOHNFLUX_SPLIT"]]
        if (force) layout.hint <- paste0(layout.hint, "; petal=J_JOHNFLUX_SPLIT")
        # An override can force or suppress the output line break, so apply the choice the audit returns.
        force <- record(source.line, source.column, "layout", "J_JOHNFLUX", if (force) "split" else "keep",
                        if (force) "keep" else "split", TRUE, layout.hint, context) == "split"
        if (force) layout.ends <- c(layout.ends, nchar(p))
        review.positions <- c(review.positions, nchar(p))
      }

      # Append the new line and keep its character positions aligned with the text.
      p <- paste0(p, join, right)
      map.line <- c(map.line, rep.int(NA_integer_, nchar(join)), rep.int(ids[j], widths[j]))
      map.column <- c(map.column, rep.int(NA_integer_, nchar(join)), columns[[j]])
    }
  }

  if (petals[["J_STRUCTURE"]]) {
    # Flag the first physical line matching a table border starting with | or +, a grammar label followed
    # by := or ::=, a dotted section number, or a footer such as Grover [Page 15].
    structure.pattern <- paste0("^(?:[|+][-+|]{2,}|[[:alnum:]_-]+\\s*::?=|",
                                "[[:digit:]]+(?:\\.[[:digit:]]+)+\\.?\\s|[[:alnum:][:space:]]+\\[Page [[:digit:]]+\\])")
    structure.line <- which(grepl(structure.pattern, lines, perl = TRUE))
    if (length(structure.line)) {
      j <- structure.line[1L]
      record(ids[j], columns[[j]][1L], "structure", "J_STRUCTURE", "reflow", "pre-filter or parse structurally",
             TRUE, "Possible numbered heading, grammar, table or page footer", substr(lines[j], 1L, 140L))
    }
  }

  # An unmatched hyphen at the end of the paragraph needs review.
  if (petals[["H_ORPHAN"]] && grepl("[-\u2010\u2011\u00ad]$", p, perl = TRUE)) {
    record(utils::tail(map.line, 1L), utils::tail(map.column, 1L), "hyphen", "H_ORPHAN", "keep", "", TRUE,
           "No same-paragraph continuation; inspect the original text.", substr(p, max(1L, nchar(p) - 69L), nchar(p)))
    review.positions <- c(review.positions, nchar(p))
  }

  list(text = p, map.line = map.line, map.column = map.column, layout.ends = layout.ends,
       review.positions = review.positions)
}

# Map each character of a whitespace-normalised line to its original column.
.reflowColumns <- function(line) {
  # Find each run of characters that is neither horizontal (\h) nor vertical (\v) whitespace.
  at <- gregexpr("[^\\h\\v]+", line, perl = TRUE)[[1L]]
  if (at[1L] < 0L) return(integer())
  widths <- attr(at, "match.length")

  # The single space between adjacent runs has no source column.
  columns <- lapply(seq_along(at), function(i) {
    c(if (i > 1L) NA_integer_, seq.int(at[i], at[i] + widths[i] - 1L))
  })
  unlist(columns, use.names = FALSE)
}

# Look for layout cues outside curly double quotes. Each nonempty entry describes the hint at that wrap.
.reflowLayoutHints <- function(physical, left.lines, right.lines, tab.width) {
  # Use original indentation and the normalised punctuation at the wrap to detect likely layout breaks.
  indent.increase <- diff(.reflowIndent(physical, tab.width)) > 0L
  opening.quote <- startsWith(right.lines, "\u201c")
  punct.ending <- !grepl("[\\p{L}\\p{M},-]$", left.lines, perl = TRUE)

  # The greedy prefix finds the last curly quote on each line. Look back to the latest line containing a
  # quote to decide whether this wrap lies inside speech.
  last.quote <- sub(".*([\u201c\u201d]).*", "\\1", left.lines, perl = TRUE)
  quote.lines <- which(last.quote %in% c("\u201c", "\u201d"))
  quote.index <- findInterval(seq_along(left.lines), quote.lines)
  in.quote <- c(FALSE, last.quote[quote.lines] == "\u201c")[quote.index + 1L]

  hints <- rep.int("", length(left.lines))
  for (i in which((indent.increase | opening.quote | punct.ending) & !in.quote)) {
    hints[i] <- paste(c(if (indent.increase[i]) "indent-increase", if (opening.quote[i]) "opening-quote",
                        if (punct.ending[i]) "non-letter-comma-hyphen-end"), collapse = "; ")
  }
  hints
}

# Check OCR-style wraps inside a word where the physical line has no visible hyphen.
.reflowUnmarkedJoin <- function(left, right, lookup, count.intact, petals) {
  # Require at least two letters or combining marks on each side. The negative look-behind on the left
  # prevents taking the end of a word that is already joined to a letter, mark, number or hyphen.
  left.match <- regexpr("(?<![\\p{L}\\p{M}\\p{N}-])[\\p{L}\\p{M}]{2,}$", left, perl = TRUE)
  if (left.match[1L] < 0L) return(NULL)

  left.word <- regmatches(left, left.match)
  right.word <- regmatches(right, regexpr("^[\\p{L}\\p{M}]{2,}", right, perl = TRUE))
  joined <- paste0(left.word, right.word)
  known <- lookup(c(joined, left.word, right.word), optional = TRUE)
  if (is.null(known) || !isTRUE(known[1L])) return(NULL)

  # Record every recognised joined form. The fusing refinement removes the space if a fragment is rejected.
  fuse <- petals[["J_UNMARKED_WORD_FUSE"]] && any(known[-1L] == FALSE, na.rm = TRUE)
  evidence <- paste0("known(joined/left/right)=", paste(known, collapse = "/"), "; intact count=", count.intact(joined))
  if (fuse) evidence <- paste0(evidence, "; petal=J_UNMARKED_WORD_FUSE")
  list(kind = "join", rule = "J_UNMARKED_WORD", choice = if (fuse) "retain" else "space",
       alternative = if (fuse) "space" else "retain", ambiguous = TRUE, evidence = evidence)
}
