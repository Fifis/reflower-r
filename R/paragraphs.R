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

# Choose paragraph boundaries before repairing words. Group the original line numbers for the audit.
.reflowParagraphs <- function(physical, normalised, indent.min, indent.base, indent.capital, tab.width, record,
                              petals, resolve = function(line, column, kind, rule, choice) choice) {
  ids <- which(nzchar(normalised))
  # Measure indentation only when an indentation or page-gap petal needs it.
  inspect <- any(petals[c("P_INDENT", "P_INDENT_CASE", "P_PAGE_GAP")])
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

  if (inspect && length(following)) {
    # An enabled blank-line petal takes priority. The case petal can veto an indentation candidate.
    candidate <- rule == "" & indent[-1L] - baseline >= indent.min
    first.text <- sub("^[\u201c\u2018\"'(\\[\\{]+", "", normalised[following], perl = TRUE)
    capital <- grepl("^\\p{Lu}", first.text, perl = TRUE)
    terminal <- grepl("[.!?\u2026][\u201d\u2019\"')\\]}]*$", normalised[previous], perl = TRUE)
    allow <- switch(indent.capital, prefer = capital | terminal, required = capital, ignore = TRUE)
    case.gate <- petals[["P_INDENT_CASE"]]
    if (petals[["P_INDENT"]]) rule[candidate & (allow | !case.gate)] <- "P_INDENT"
    if (case.gate) rule[candidate & !allow] <- "P_INDENT_CASE"

    # In indent mode a page gap can lie within a paragraph. Record that choice for review.
    form.feed <- grepl("\f", physical, fixed = TRUE)
    feed.count <- cumsum(form.feed)
    page.gap <- form.feed[following] | (feed.count[following - 1L] > feed.count[previous])
    if (petals[["P_PAGE_GAP"]]) rule[rule == "" & (blank.gap | page.gap)] <- "P_PAGE_GAP"
  }

  split.before <- rule %in% c("P_BLANK", "P_INDENT")
  for (i in which(nzchar(rule))) {
    line <- following[i]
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
    } else {
      # Use the first content column for the audit, even when tabs occupy several visual columns.
      evidence <- paste0("indent=", indent[i + 1L], "; baseline=", baseline, "; threshold=", indent.min,
                         "; capital=", capital[i], "; previous-terminal=", terminal[i],
                         "; blank-gap=", blank.gap[i], "; form-feed=", page.gap[i])
      left <- normalised[previous[i]]
      context <- paste0(substr(left, max(1L, nchar(left) - 64L), nchar(left)), " \u23ce ",
                        substr(normalised[line], 1L, 65L))
      # Record the rule's own choice. The audit applies the same override again and notes it in the evidence.
      own <- if (rule[i] == "P_INDENT") "split" else "keep"
      record(line, column, "paragraph", rule[i], own, if (own == "split") "keep" else "split", TRUE,
             evidence, context, paragraph.number = paragraph.number)
    }
  }
  # Group the lines only after every paragraph decision, including overrides, has been settled.
  group <- cumsum(c(TRUE, split.before))
  # Review labels go at the end of the earlier line, even when the candidate was kept together.
  review.lines <- previous[nzchar(rule) & rule != "P_BLANK"]
  list(groups = unname(split(ids, group)), baseline = baseline, review.lines = review.lines)
}
