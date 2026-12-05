# Measure leading whitespace in visual columns. Tabs advance to the next tab stop.
.reflowIndent <- function(lines, tab.width) {
  lines <- sub("^\f+", "", lines)
  indent <- attr(regexpr("^\\h*", lines, perl = TRUE), "match.length")
  leading <- substr(lines, 1L, indent)
  for (i in which(grepl("\t", leading, fixed = TRUE))) {
    column <- 0
    for (ch in strsplit(leading[i], "", fixed = TRUE)[[1L]]) {
      column <- if (ch == "\t") column + (tab.width - column %% tab.width) else column + 1L
    }
    indent[i] <- column
  }
  indent
}

# A hanging indent starts an entry at the baseline and indents its continuation lines, as in a bibliography.
# Use the document-wide pattern to distinguish these continuations from indented first lines.
.hangingIndent <- function(indented) {
  # Require the first line to be below the indented-line threshold, where a new entry would start.
  if (length(indented) < 2L || indented[1L]) return(FALSE)

  # rle() groups consecutive lines with the same indentation status. Each run has a length and a TRUE/FALSE
  # value. Require at least two indented runs, whose average length is at least that of the baseline runs.
  runs <- rle(indented)
  sum(runs$values) >= 2L && mean(runs$lengths[runs$values]) >= mean(runs$lengths[!runs$values])
}

# Choose paragraph boundaries before repairing words. Group the original line numbers for the audit.
# `prefixed` marks the physical lines from which a quotation or comment prefix was removed. `flowed` describes
# format=flowed text: the quote `depth`, whether each line is `soft` (ends in a space) and the `signature` separator.
.reflowParagraphs <- function(physical, normalised, indent.min, indent.base, indent.capital, tab.width, record,
                              petals, resolve = function(line, column, kind, rule, choice) choice, prefixed = NULL,
                              flowed = NULL) {
  ids <- which(nzchar(normalised))
  # Measure indentation only when an indentation or page-gap petal needs it.
  inspect <- any(petals[c("P_INDENT", "P_INDENT_CASE", "P_PAGE_GAP", "P_INDENT_CHANGE", "P_HANGING")])
  baseline <- if (inspect) if (is.null(indent.base)) 0L else indent.base
  if (!length(ids)) return(list(groups = list(), baseline = baseline, review.lines = integer()))
  if (inspect) {
    indent <- .reflowIndent(physical[ids], tab.width)
    if (is.null(indent.base)) baseline <- min(indent)
  }

  previous <- utils::head(ids, -1L)
  following <- ids[-1L]
  blank.gap <- following - previous > 1L
  rule <- rep("", length(following))
  if (petals[["P_BLANK"]]) rule[blank.gap] <- "P_BLANK"
  # Compare consecutive nonblank lines by their physical line numbers. Gaining or losing a stripped prefix
  # separates quoted text from a reply. An existing blank-line decision takes precedence.
  if (petals[["P_PREFIX"]] && !is.null(prefixed)) {
    rule[rule == "" & prefixed[following] != prefixed[previous]] <- "P_PREFIX"
  }

  # At boundaries still open, use the sender's format=flowed cues before applying indentation rules.
  # A signature splits on either side. Next compare the quote depths, then check whether the previous
  # line is fixed, which means it carries no soft-break space at its end.
  flowed.rules <- c("P_SIGNATURE", "P_QUOTE_DEPTH", "P_FLOWED")
  if (!is.null(flowed)) {
    if (petals[["P_SIGNATURE"]]) {
      rule[rule == "" & (flowed$signature[following] | flowed$signature[previous])] <- "P_SIGNATURE"
    }
    if (petals[["P_QUOTE_DEPTH"]]) {
      rule[rule == "" & flowed$depth[following] != flowed$depth[previous]] <- "P_QUOTE_DEPTH"
    }
    if (petals[["P_FLOWED"]]) rule[rule == "" & !flowed$soft[previous]] <- "P_FLOWED"
  }

  if (inspect && length(following)) {
    # Consider only boundaries that the blank-line and prefix rules have left open.
    # For the case check, skip opening quotes and brackets before testing for a Unicode capital (\p{Lu}).
    # The preceding line can end in terminal punctuation followed by any number of closing quotes or brackets.
    candidate <- rule == "" & indent[-1L] - baseline >= indent.min
    first.text <- sub("^[\u201c\u2018\"'(\\[\\{]+", "", normalised[following], perl = TRUE)
    capital <- grepl("^\\p{Lu}", first.text, perl = TRUE)
    terminal <- grepl("[.!?\u2026][\u201d\u2019\"')\\]}]*$", normalised[previous], perl = TRUE)
    allow <- switch(indent.capital, prefer = capital | terminal, required = capital, ignore = TRUE)
    case.gate <- petals[["P_INDENT_CASE"]]
    if (petals[["P_INDENT"]]) rule[candidate & (allow | !case.gate)] <- "P_INDENT"
    if (case.gate) rule[candidate & !allow] <- "P_INDENT_CASE"

    # Classify each line by its visual indent above the baseline. In a hanging layout, a line below the threshold
    # starts an entry. Reverse the first-line indentation decisions while preserving blank-line and prefix breaks.
    indented <- indent - baseline >= indent.min
    hanging <- petals[["P_HANGING"]] && .hangingIndent(indented)
    if (hanging) {
      rule[rule %in% c("P_INDENT", "P_INDENT_CASE")] <- ""
      rule[rule == "" & !indented[-1L]] <- "P_HANGING"
    }

    # In indent mode a page gap can lie within a paragraph. Record that choice for review.
    form.feed <- grepl("\f", physical, fixed = TRUE)
    feed.count <- cumsum(form.feed)
    page.gap <- form.feed[following] | (feed.count[following - 1L] > feed.count[previous])
    if (petals[["P_PAGE_GAP"]]) rule[rule == "" & (blank.gap | page.gap)] <- "P_PAGE_GAP"

    # Establish the expected body indentation separately for each paragraph, as in fmt's crown margin.
    # The first line can have its own indent. The next line supplies the reference for the rest of the paragraph.
    # A later departure of at least indent.min visual columns suggests a break.
    if (petals[["P_INDENT_CHANGE"]]) {
      body <- NA_integer_
      for (i in seq_along(following)) {
        # A known split resets the reference. Otherwise use this line to establish the body indent if needed.
        # Compare later lines only at undecided boundaries, so an earlier rule to keep two lines together wins.
        if (rule[i] %in% c("P_BLANK", "P_PREFIX", "P_INDENT", "P_HANGING", flowed.rules)) {
          body <- NA_integer_
        } else if (is.na(body)) {
          body <- indent[i + 1L]
        } else if (rule[i] == "" && abs(indent[i + 1L] - body) >= indent.min) {
          rule[i] <- "P_INDENT_CHANGE"
          body <- NA_integer_
        }
      }
    }
  }

  split.rules <- c("P_BLANK", "P_INDENT", "P_INDENT_CHANGE", "P_HANGING", "P_PREFIX", flowed.rules)
  split.before <- rule %in% split.rules
  for (i in which(nzchar(rule))) {
    line <- following[i]
    # Match the first character outside horizontal or vertical whitespace. This is a source character
    # column, whereas the indentation test measures visual columns and expands tabs.
    column <- regexpr("[^\\h\\v]", physical[line], perl = TRUE)[1L]
    # A user override can turn a split into a keep or the reverse. Settle the choice before numbering the
    # paragraph, so that a split is recorded against the new paragraph and a keep against the continuing one.
    choice <- resolve(line, column, "paragraph", rule[i], if (split.before[i]) "split" else "keep")
    split.before[i] <- choice == "split"
    paragraph.number <- 1L + sum(split.before[seq_len(i)])
    if (rule[i] == "P_BLANK") {
      record(line, column, "paragraph", rule[i], "split", "", FALSE,
             "Blank-line separator; paragraph boundary is mandatory.", substr(normalised[line], 1L, 70L),
             paragraph.number = paragraph.number)
    } else if (rule[i] %in% flowed.rules) {
      # Format=flowed boundaries are stated by the sender, so they are not ambiguous.
      evidence <- paste0("format=flowed; quote depth previous=", flowed$depth[previous[i]], ", current=",
                         flowed$depth[line], "; previous line ", if (flowed$soft[previous[i]]) "flowed" else "fixed",
                         if (flowed$signature[line] || flowed$signature[previous[i]]) "; signature separator")
      record(line, column, "paragraph", rule[i], "split", "keep", FALSE, evidence, substr(normalised[line], 1L, 70L),
             paragraph.number = paragraph.number)
    } else {
      # Include the indentation measurements when available. Prefix changes can also create a paragraph
      # without any indentation rules enabled, in which case the prefix status supplies the evidence.
      evidence <- if (inspect) {
        paste0("indent=", indent[i + 1L], "; baseline=", baseline, "; threshold=", indent.min,
               "; capital=", capital[i], "; previous-terminal=", terminal[i],
               "; blank-gap=", blank.gap[i], "; form-feed=", page.gap[i], if (hanging) "; hanging-indent layout")
      } else {
        ""
      }
      if (rule[i] == "P_PREFIX") {
        evidence <- paste0("prefixed previous=", prefixed[previous[i]], "; prefixed current=", prefixed[line],
                           if (nzchar(evidence)) "; ", evidence)
      }
      left <- normalised[previous[i]]
      context <- paste0(substr(left, max(1L, nchar(left) - 64L), nchar(left)), " \u23ce ",
                        substr(normalised[line], 1L, 65L))
      # Record the rule's own choice. The audit applies the same override again and notes it in the evidence.
      own <- if (rule[i] %in% split.rules) "split" else "keep"
      record(line, column, "paragraph", rule[i], own, if (own == "split") "keep" else "split", TRUE,
             evidence, context, paragraph.number = paragraph.number)
    }
  }
  # Group the lines only after every paragraph decision, including overrides, has been settled.
  group <- cumsum(c(TRUE, split.before))
  # Review labels go at the end of the earlier line, even when the candidate was kept together.
  review.lines <- previous[nzchar(rule) & !rule %in% c("P_BLANK", flowed.rules)]
  list(groups = unname(split(ids, group)), baseline = baseline, review.lines = review.lines)
}
