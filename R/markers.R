# Find the last character that survived joining for each flagged physical line.
.reflowReviewPositions <- function(map.line, review.ids) {
  if (!length(review.ids)) return(integer())
  # Search from the end of the map so each line contributes its last surviving character.
  from.end <- match(review.ids, rev(map.line), nomatch = 0L)
  length(map.line) + 1L - from.end[from.end > 0L]
}

# Insert ambiguity markers only after all lexical and sentence decisions have been made.
.renderReflowParagraph <- function(text, ends, positions, marker) {
  # Derive sentence start positions from their end positions.
  starts <- c(1L, utils::head(ends, -1L) + 1L)

  # Extract sentences, retaining both original and whitespace-trimmed versions.
  raw <- substring(text, starts, ends)
  result <- trimws(raw)
  if (!length(positions)) return(result)

  # Remove duplicate marker positions and arrange them in ascending order.
  positions <- sort(unique(positions))

  for (i in seq_along(result)) {
    # Select marker positions belonging to the current sentence.
    lower <- if (i == 1L) 0L else ends[i - 1L] + 1L
    at <- positions[positions >= lower & positions <= ends[i]]
    if (!length(at) || !nzchar(result[i])) next

    # Count leading whitespace removed by trimws().
    left.pad <- nchar(raw[i]) - nchar(trimws(raw[i], which = "left"))

    # Subtract the trimmed leading spaces when converting to a position within the output line. If a
    # marker fell in whitespace that was cut away, place it at the nearest edge of the trimmed text.
    cuts <- sort(unique(pmax(0L, pmin(nchar(result[i]), at - starts[i] + 1L - left.pad))))

    # Split the sentence at the ambiguous positions.
    parts <- substring(result[i], c(1L, cuts + 1L), c(cuts, nchar(result[i])))

    # Reassemble the sentence, inserting a marker at every split.
    result[i] <- paste(parts, collapse = marker)
  }
  result
}
