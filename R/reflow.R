# Empty audit table with the same column types as a populated table.
.emptyReflowAudit <- function() {
  data.frame(id = character(), paragraph = integer(), line = integer(), column = integer(), kind = character(),
             rule = character(), choice = character(), alternative = character(), ambiguous = logical(),
             evidence = character(), context = character(), stringsAsFactors = FALSE)
}

# Map each character of a whitespace-normalised line to its original column.
.reflowColumns <- function(line) {
  # The normalised line consists of non-whitespace runs separated by single spaces.
  at <- gregexpr("[^\\h\\v]+", line, perl = TRUE)[[1L]]
  if (at[1L] < 0L) return(integer())
  widths <- attr(at, "match.length")

  # Original characters keep their columns; normalised spaces have no source column.
  columns <- lapply(seq_along(at), function(i) {
    c(if (i > 1L) NA_integer_, seq.int(at[i], at[i] + widths[i] - 1L))
  })
  unlist(columns, use.names = FALSE)
}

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
#' @param mark Add review markers at ambiguous hyphen, paragraph, joining and layout decisions?
#'   Paragraph markers follow the preceding physical line, including at the end of an inferred paragraph.
#'   With `group.quotes = TRUE`, markers also flag sentence boundaries kept inside speech.
#' @param marker Non-empty, single-line character string inserted literally when `mark = TRUE`.
#' @param audit Which decisions to include in the audit table: `"all"` (default) or `"ambiguous"`.
#'   Ordinary whitespace joins and punctuation outside the existing sentence candidate pattern are not recorded.
#' @param paragraphs How to find paragraphs. `"blank"` uses whitespace-only lines. `"indent"` uses indentation
#'   and can join across page gaps. `"both"` uses either signal, with blank lines taking priority.
#' @param indent.min Minimum number of visual columns above the baseline for an indentation candidate.
#' @param indent.base Baseline indentation in visual columns. `NULL` uses the smallest indent among nonblank lines.
#' @param indent.capital With `"prefer"`, look for an opening capital or terminal punctuation on the preceding line.
#'   `"required"` requires a capital and `"ignore"` accepts indentation alone. Opening quotes and brackets are skipped.
#' @param tab.width Number of visual columns between tab stops when measuring indentation.
#' @param repair.unmarked Check for words split at a physical line break without a hyphen. Requires a local dictionary.
#' @param layout With `"audit"`, record layout hints. `"johnflux"` also creates output line breaks at those hints.
#'   `"ignore"` suppresses layout hints. Paragraph boundaries take priority in all three modes.
#' @param group.quotes Keep sentences within curly double quotes together. Grouping uses the most recent curly quote.
#' @details At a physical wrap, remove the hyphen when the joined word is recognised and either fragment is rejected.
#'   Otherwise retain it and fuse the lines. Two recognised fragments with an unrecognised joined form are retained
#'   as a compound; other unresolved cases receive a marker if requested. Suspended forms keep their separating space.
#'   Inline hyphens and paragraph boundaries are preserved. Markers are inserted after sentence analysis.
#'
#'   A wrap next to punctuation can join without a space. For unmarked word repairs, the joined spelling must be
#'   recognised and at least one separate fragment rejected. If no dictionary is available, this check is skipped.
#'   Possible headings, grammar lines, tables and page footers are flagged in the audit for review.
#'
#'   The audit records accepted and rejected sentence candidates, decisions at physical joins, and paragraph decisions.
#'   Ambiguity flags indicate places to review. The underlying rule still determines where to split the text.
#'   The audit is independent of `mark`: neither its coordinates nor its context contain inserted markers.
#'
#'   Source coordinates are one-based physical line numbers and Unicode character columns in the input,
#'   before whitespace normalisation, joining, hyphen removal or marker insertion. Embedded newlines are
#'   expanded into physical lines first; tabs count as one character, not a visual tab stop.
#'   Sentence records point to the first character of the punctuation run, hyphen records to the original hyphen,
#'   and paragraph decisions to the first non-whitespace character of the line being considered.
#'   A split is recorded against the new paragraph and a keep against the continuing paragraph.
#'   A forced paragraph ending without terminal punctuation points to its last character.
#'   Audit IDs have the form `line:column:kind` and refer to the unchanged input.
#'
#' @return A list with three components:
#'   \describe{
#'     \item{`text`}{Character vector of output lines, usually sentences, with one empty element between paragraphs.
#'       Whitespace is normalised and case is retained. Wrapped hyphens may be removed.}
#'     \item{`audit`}{Data frame with columns `id`, `paragraph`, `line`, `column`, `kind`, `rule`, `choice`,
#'       `alternative`, `ambiguous`, `evidence` and `context`. An empty alternative denotes a forced decision.
#'       Hyphen alternatives may contain several choices separated by ` | `. Context is unmarked.}
#'     \item{`summary`}{List containing counts of paragraphs, output lines (`sentences`), and audit decisions,
#'       counts by decision kind and rule, dictionary language and whether the dictionary was loaded.
#'       `paragraph.mode`, `indent.baseline` and `paragraph.end.lines` describe the chosen paragraph grouping.
#'       Counts include all recorded decisions even when `audit = "ambiguous"`.}
#'   }
#' @export
#' @examples
#' data(prose)
#' result <- reflow(prose[100:130])
#' writeLines(result$text)
#' result$audit
#' result$summary
#' indented <- c("    A paragraph starts here", "and continues here.", "    This starts another paragraph.")
#' writeLines(reflow(indented, paragraphs = "indent")$text)
reflow <- function(x, abbreviations = abbrevs(), lang = c("UK", "GB", "USA", "EN"),
                   mark = FALSE, marker = "!CHECK!", audit = c("all", "ambiguous"),
                   paragraphs = c("blank", "indent", "both"), indent.min = 2L, indent.base = NULL,
                   indent.capital = c("prefer", "required", "ignore"), tab.width = 8L,
                   repair.unmarked = TRUE, layout = c("audit", "johnflux", "ignore"), group.quotes = FALSE) {

  # --- 1. Validate arguments and initialise -----------------------------------

  if (!is.character(x) || anyNA(x)) stop("x must be character without NA.")
  lang <- lang[1L]
  if (!is.character(lang) || length(lang) != 1L || is.na(lang) || !lang %in% c("UK", "GB", "USA", "EN")) {
    stop("lang must be UK, GB, USA or EN.")
  }
  lang <- if (lang == "USA") "en_US" else "en_GB"
  if (!is.logical(mark) || length(mark) != 1L || is.na(mark)) stop("mark must be TRUE or FALSE.")
  if (!is.character(marker) || length(marker) != 1L || is.na(marker) || !nzchar(marker) || grepl("[\r\n]", marker)) {
    stop("marker must be a nonempty, single-line character string.")
  }
  marker <- enc2utf8(marker)
  audit <- match.arg(audit)
  paragraphs <- match.arg(paragraphs)
  indent.capital <- match.arg(indent.capital)
  layout <- match.arg(layout)
  if (!is.logical(repair.unmarked) || length(repair.unmarked) != 1L || is.na(repair.unmarked)) {
    stop("repair.unmarked must be TRUE or FALSE.")
  }
  if (!is.logical(group.quotes) || length(group.quotes) != 1L || is.na(group.quotes)) {
    stop("group.quotes must be TRUE or FALSE.")
  }
  if (!is.numeric(indent.min) || length(indent.min) != 1L || !is.finite(indent.min) || indent.min < 1) {
    stop("indent.min must be a number of at least one visual column.")
  }
  if (!is.null(indent.base) &&
      (!is.numeric(indent.base) || length(indent.base) != 1L || !is.finite(indent.base) || indent.base < 0)) {
    stop("indent.base must be NULL or a non-negative number of visual columns.")
  }
  if (!is.numeric(tab.width) || length(tab.width) != 1L || !is.finite(tab.width) ||
      tab.width < 1 || tab.width != floor(tab.width)) {
    stop("tab.width must be a positive whole number.")
  }

  # Defer dictionary loading until a wrapped word actually needs checking.
  dictionary <- NULL
  check.unmarked <- repair.unmarked
  rows <- list()
  sentences.count <- 0L

  # Append a decision to the audit without changing the text or the chosen action.
  # Paragraph decisions supply their group number directly because they are recorded before reflow.
  record <- function(line, column, kind, rule, choice, alternative, ambiguous, evidence, context,
                     paragraph.number = paragraph) {
    rows[[length(rows) + 1L]] <<- data.frame(
      id = paste(line, column, kind, sep = ":"), paragraph = paragraph.number, line = as.integer(line),
      column = as.integer(column), kind = kind, rule = rule, choice = choice, alternative = alternative,
      ambiguous = ambiguous, evidence = evidence, context = context, stringsAsFactors = FALSE)
    invisible(NULL)
  }

  # --- 2. Identify paragraphs and preserve original line numbers ---------------

  # Split into physical lines first, so blank lines and embedded newlines count in the source coordinates.
  text <- gsub("\r\n?", "\n", paste(enc2utf8(x), collapse = "\n"))
  physical <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  normalised <- trimws(gsub("[\\h\\v]+", " ", physical, perl = TRUE))
  grouping <- .reflowParagraphs(physical, normalised, paragraphs, indent.min, indent.base, indent.capital,
                                tab.width, record)
  groups <- grouping$groups
  review.lines <- if (mark && length(grouping$review.lines)) seq_along(physical) %in% grouping$review.lines
  output <- vector("list", length(groups))

  # Likely sentence starters help distinguish terminal periods from abbreviations.
  starters <- c("I", "He", "She", "It", "We", "They", "You", "The", "This", "That", "These", "Those",
                "There", "Here", "Then", "However", "Nevertheless", "But", "And", "Moreover", "Therefore",
                "Thus", "Meanwhile", "Although", "When", "After", "Before", "If", "For", "In", "On", "At",
                "As", "A", "An", "What", "Who", "Why", "How"
                , "Next", "Instead", "Finally")

  # Identify +---+, ::=, 3.2.1. Intro, and Grover [Page 15]
  structure.pattern <- paste0("^(?:[|+][-+|]{2,}|[[:alnum:]_-]+\\s*::?=|",
                              "[[:digit:]]+(?:\\.[[:digit:]]+)+\\.?\\s|[[:alnum:][:space:]]+\\[Page [[:digit:]]+\\])")

  for (paragraph in seq_along(groups)) {

    # --- 3. Reconstruct the paragraph and its source-coordinate map -----------

    # Paragraph groups retain the physical line numbers of their content.
    ids <- groups[[paragraph]]
    lines <- normalised[ids]
    columns <- lapply(physical[ids], .reflowColumns)

    # map.line[k] and map.column[k] locate character k of the reconstructed paragraph in the original input.
    # Inter-line spaces have NA coordinates; collapsed within-line spaces have NA columns.
    # Removed hyphens are deleted from both maps.
    p <- lines[1L]
    map.line <- rep.int(ids[1L], nchar(p))
    map.column <- columns[[1L]]
    mark.positions <- integer()
    layout.ends <- integer()

    # Find candidate wraps up front, so a paragraph with only ordinary joins can be assembled in one operation.
    left.lines <- utils::head(lines, -1L)
    right.lines <- lines[-1L]
    hyphen.wrap <- grepl("[-\u2010\u2011\u00ad]$", left.lines, perl = TRUE)
    dash.wrap <- grepl("[\u2013\u2014]$", left.lines, perl = TRUE)
    punct.wrap <- !hyphen.wrap & !dash.wrap & (grepl("^[,;:!?%)\\]}]", right.lines, perl = TRUE) |
                   grepl("[(\\[{]$", left.lines, perl = TRUE))
    unmarked.wrap <- check.unmarked & grepl("[\\p{L}\\p{M}]$", left.lines, perl = TRUE) &
      grepl("^\\p{Ll}[\\p{L}\\p{M}]", right.lines, perl = TRUE)
    layout.wrap <- rep(FALSE, length(left.lines))
    if (layout != "ignore" && length(left.lines)) {
      indent.increase <- diff(.reflowIndent(physical[ids], tab.width)) > 0L
      opening.quote <- startsWith(right.lines, "\u201c")
      punct.ending <- !grepl("[\\p{L}\\p{M},-]$", left.lines, perl = TRUE)
      layout.wrap <- indent.increase | opening.quote | punct.ending
      last.quote <- sub(".*([\u201c\u201d]).*", "\\1", left.lines, perl = TRUE)
    }
    if (!any(hyphen.wrap | punct.wrap | unmarked.wrap | layout.wrap)) {
      p <- paste(lines, collapse = " ")
      map.line <- unlist(lapply(seq_along(lines), function(j) {
        c(if (j > 1L) NA_integer_, rep.int(ids[j], nchar(lines[j])))
      }), use.names = FALSE)
      map.column <- unlist(lapply(seq_along(lines), function(j) {
        c(if (j > 1L) NA_integer_, columns[[j]])
      }), use.names = FALSE)
    } else {

      # --- 4. Resolve joins at physical line boundaries -----------------------

      in.quote <- FALSE
      for (j in seq.int(2L, length(lines))) {
        wrap <- j - 1L
        right <- lines[j]
        join <- " "
        if (layout != "ignore" && last.quote[wrap] %in% c("\u201c", "\u201d")) {
          in.quote <- last.quote[wrap] == "\u201c"
        }
        layout.hint <- layout.wrap[wrap] && !in.quote
        if (hyphen.wrap[wrap] || punct.wrap[wrap] || (check.unmarked && unmarked.wrap[wrap]) || layout.hint) {
          # Save the source position before changing the text at the join.
          source.line <- ids[wrap]
          source.column <- utils::tail(columns[[wrap]], 1L)
          context <- paste0(substr(p, max(1L, nchar(p) - 64L), nchar(p)), " \u23ce ", substr(right, 1L, 65L))
        }

        if (hyphen.wrap[wrap]) {
          hyphen <- substr(p, nchar(p), nchar(p))

          # Extract word fragments on either side, allowing internal hyphens and apostrophes.
          left.match <- regexpr("[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*[-\u2010\u2011\u00ad]$",
                                p, perl = TRUE)
          right.match <- regexpr("^[\\p{L}\\p{M}]+(?:[-\u2010\u2011'\u2019][\\p{L}\\p{M}]+)*", right, perl = TRUE)

          # Default when the line break does not lie between two word fragments.
          rule <- "H_NONLEXICAL"
          choice <- "space"
          ambiguous <- TRUE
          evidence <- "Could not extract two alphabetic fragments."

          if (left.match[1L] > 0L && right.match[1L] > 0L) {
            left.word <- regmatches(p, left.match)
            left.word <- substr(left.word, 1L, nchar(left.word) - 1L)
            right.word <- regmatches(right, right.match)
            evidence <- paste0("left=", left.word, "; right=", right.word)

            # A soft hyphen explicitly indicates a discretionary word break.
            if (hyphen == "\u00ad") {
              rule <- "H_SOFT"
              choice <- "drop"
              ambiguous <- FALSE
              evidence <- paste0(evidence, "; soft hyphen (U+00AD)")

            # Preserve a non-breaking hyphen, but flag the unexpected physical break.
            } else if (hyphen == "\u2011") {
              rule <- "H_NONBREAKING"
              choice <- "retain"
              evidence <- paste0(evidence, "; non-breaking hyphen (U+2011)")

            } else {
              if (is.null(dictionary)) dictionary <- .loadDictionary(lang)

              # Check the fused word and both separate fragments (not the hyphenated spelling).
              fused <- paste0(left.word, right.word)
              known <- dictionary(c(fused, left.word, right.word))
              evidence <- paste0(evidence, "; joined=", fused, "; known(joined/left/right)=",
                                 paste(known, collapse = "/"))

              # The fused word exists and at least one separate fragment does not.
              if (known[1L] && !all(known[-1L])) {
                rule <- "H_JOIN_FRAGMENT"
                choice <- "drop"
                ambiguous <- FALSE

              # Suspended compounds retain their separating space: first- and second-order.
              } else if (tolower(right.word) %in% c("and", "or", "to", "but") &&
                         (known[2L] || nchar(left.word) > 1L)) {
                rule <- "H_SUSPENDED"
                choice <- "space"

              } else {
                # Preserve the hyphen; the existing heuristic trusts two recognised fragments.
                choice <- "retain"
                ambiguous <- known[1L] || !all(known[-1L])
                rule <- if (!ambiguous) "H_COMPOUND" else if (known[1L]) "H_BOTH_PLAUSIBLE" else "H_UNKNOWN"
              }
            }
          }

          # Log every hyphen decision, even if it is not considered ambiguous by the current rules.
          alternative <- paste(setdiff(c("drop", "retain", "space"), choice), collapse = " | ")
          record(source.line, source.column, "hyphen", rule, choice, alternative, ambiguous, evidence, context)

          # Apply the chosen action and keep the coordinate map aligned with the text.
          if (choice == "drop") {
            p <- substr(p, 1L, nchar(p) - 1L)
            map.line <- utils::head(map.line, -1L)
            map.column <- utils::head(map.column, -1L)
          }
          join <- if (choice == "space") " " else ""

          # Marker positions refer to reconstructed text, NOT original source coordinates.
          if (mark && ambiguous) mark.positions <- c(mark.positions, nchar(p))
        } else if (punct.wrap[wrap]) {
          # Remove the space before closing punctuation or after an opening bracket.
          join <- ""
          record(source.line, source.column, "join", "J_PUNCT", "retain", "space", TRUE,
                 "Punctuation at physical line boundary", context)
          if (mark) mark.positions <- c(mark.positions, nchar(p))
        } else if (check.unmarked && unmarked.wrap[wrap]) {
          # OCR sometimes omits a wrap hyphen. Check the word fragments on either side of this physical break.
          left.match <- regexpr("(?<![\\p{L}\\p{M}\\p{N}-])[\\p{L}\\p{M}]{2,}$", p, perl = TRUE)
          if (left.match[1L] > 0L) {
            left.word <- regmatches(p, left.match)
            right.word <- regmatches(right, regexpr("^[\\p{L}\\p{M}]{2,}", right, perl = TRUE))
            if (is.null(dictionary)) dictionary <- .loadDictionary(lang, optional = TRUE)
            check.unmarked <- !is.null(dictionary)
            if (check.unmarked) {
              known <- dictionary(c(paste0(left.word, right.word), left.word, right.word))
              if (isTRUE(known[1L])) {
                # Retain the space when both fragments are valid words in their own right.
                fuse <- any(known[-1L] == FALSE, na.rm = TRUE)
                if (fuse) join <- ""
                record(source.line, source.column, "join", "J_UNMARKED_WORD", if (fuse) "retain" else "space",
                       if (fuse) "space" else "retain", TRUE,
                       paste0("known(joined/left/right)=", paste(known, collapse = "/")), context)
                if (mark) mark.positions <- c(mark.positions, nchar(p))
              }
            }
          }
        }

        # Layout hints apply only to joins that still have a space, outside curly double quotes.
        if (layout.hint && nzchar(join)) {
          hints <- c(if (indent.increase[wrap]) "indent-increase", if (opening.quote[wrap]) "opening-quote",
                     if (punct.ending[wrap]) "non-letter-comma-hyphen-end")
          force <- layout == "johnflux"
          record(source.line, source.column, "layout", "J_JOHNFLUX", if (force) "split" else "keep",
                 if (force) "keep" else "split", TRUE, paste(hints, collapse = "; "), context)
          if (force) layout.ends <- c(layout.ends, nchar(p))
          if (mark) mark.positions <- c(mark.positions, nchar(p))
        }

        # Append the next line and its corresponding original character positions.
        p <- paste0(p, join, right)
        map.line <- c(map.line, rep.int(NA_integer_, nchar(join)), rep.int(ids[j], nchar(right)))
        map.column <- c(map.column, rep.int(NA_integer_, nchar(join)), columns[[j]])
      }
    }

    # Flag the first line that looks like a heading, table, grammar rule or page footer.
    structure.line <- which(grepl(structure.pattern, lines, perl = TRUE))
    if (length(structure.line)) {
      j <- structure.line[1L]
      record(ids[j], columns[[j]][1L], "structure", "J_STRUCTURE", "reflow", "pre-filter or parse structurally",
             TRUE, "Possible numbered heading, grammar, table or page footer", substr(lines[j], 1L, 140L))
    }

    # A paragraph-ending hyphen cannot be repaired across a chosen paragraph boundary.
    if (grepl("[-\u2010\u2011\u00ad]$", p, perl = TRUE)) {
      record(utils::tail(map.line, 1L), utils::tail(map.column, 1L), "hyphen", "H_ORPHAN", "keep", "", TRUE,
             "No same-paragraph continuation; inspect the original text.", substr(p, max(1L, nchar(p) - 69L), nchar(p)))
      if (mark) mark.positions <- c(mark.positions, nchar(p))
    }

    # Find the end of each flagged physical line in the reconstructed text, after any hyphen removal.
    review.ids <- ids[review.lines[ids]]
    if (length(review.ids)) {
      from.end <- match(review.ids, rev(map.line), nomatch = 0L)
      mark.positions <- c(mark.positions, length(map.line) + 1L - from.end[from.end > 0L])
    }

    # --- 5. Identify candidate sentence boundaries ----------------------------

    # Find potential endings, including trailing quotation marks or brackets, followed by whitespace.
    at <- gregexpr("[.!?]+[\\)\\]\\}\u201d\u2019\"']*(?=\\h+)", p, perl = TRUE)[[1L]]
    widths <- attr(at, "match.length")
    ends <- layout.ends
    inside.quote <- rep(FALSE, length(at))
    if (group.quotes) {
      quotes <- gregexpr("[\u201c\u201d]", p, perl = TRUE)[[1L]]
      if (quotes[1L] > 0L) {
        # Include closing quotes attached to candidates before deciding whether they are still inside speech.
        quote.index <- findInterval(at + widths - 1L, quotes)
        inside.quote <- c(FALSE, substring(p, quotes, quotes) == "\u201c")[quote.index + 1L]
      }
    }

    if (at[1L] > 0L) {
      for (i in seq_along(at)) {
        pos <- at[i]
        end <- pos + widths[i] - 1L
        before <- substr(p, 1L, pos - 1L)
        after <- sub("^[\\h\u201c\u2018\"'(\\[\\{]+", "", substring(p, end + 1L), perl = TRUE)
        punct <- sub("[^.!?].*$", "", substring(p, pos, end))

        # Extract the preceding token and the next word for both decisions and audit evidence.
        word <- regmatches(before, regexpr("[\\p{L}\\p{M}\\p{N}]+(?:\\.[\\p{L}\\p{M}\\p{N}]+)*$",
                                            before, perl = TRUE))
        if (!length(word)) word <- ""
        low.word <- tolower(word)
        next.word <- sub("[^\\p{L}\\p{N}].*$", "", after, perl = TRUE)
        is.starter <- next.word %in% starters
        upper <- grepl("^\\p{Lu}", after, perl = TRUE)
        lower <- grepl("^\\p{Ll}", after, perl = TRUE)
        number <- grepl("^\\p{N}", after, perl = TRUE)
        can.start <- upper || number
        closer <- end > pos + nchar(punct) - 1L

        # Default choice: split before a capital or number, otherwise keep the text together.
        # Do not use 'next' to reject a candidate: rejected boundaries must also be audited.
        choice <- if (can.start) "split" else "keep"
        rule <- if (can.start) "S_DEFAULT" else if (lower) "S_LOWERCASE" else "S_NEXT_NOT_CAPITAL"
        ambiguous <- !can.start
        flags <- character()

        # --- 6. Classify and audit the existing sentence rules ----------------

        if (punct == ".") {
          # Titles normally introduce names; I and A may be initials.
          if (low.word %in% abbreviations$title) {
            rule <- "S_TITLE"
            if (!is.starter || next.word %in% c("I", "A")) choice <- "keep"
            ambiguous <- TRUE
            flags <- c(flags, "CHK12-like")

          # References normally introduce identifiers or numbers.
          } else if (low.word %in% abbreviations$reference) {
            rule <- "S_REFERENCE"
            if (!is.starter) choice <- "keep"
            ambiguous <- TRUE
            flags <- c(flags, "CHK12-like")

          # Only al., vs. and v. can split when followed by a likely sentence starter.
          } else if (low.word %in% abbreviations$connective) {
            rule <- "S_CONNECTIVE"
            if (!is.starter || !low.word %in% c("al", "vs", "v")) choice <- "keep"
            ambiguous <- TRUE
            flags <- c(flags, "CHK12-like")

          # Initials, dotted acronyms and flexible abbreviations are context-dependent.
          } else if (low.word %in% abbreviations$flexible ||
                     grepl("^\\p{Lu}$|^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)) {
            rule <- "S_ABBREVIATION"
            if (grepl("^(?:\\p{L}\\.)+\\p{L}$", word, perl = TRUE)) rule <- "S_DOTTED"
            if (grepl("^\\p{Lu}$", word, perl = TRUE)) rule <- "S_INITIAL"
            if (!is.starter && !(end > pos && upper)) choice <- "keep"
            ambiguous <- TRUE
            if (low.word %in% abbreviations$flexible) flags <- c(flags, "CHK12-like")

          # The following classifications add review evidence only; they do not change the default choice.
          } else if (grepl("\\p{Lu}{2}$", word, perl = TRUE)) {
            rule <- "S_CAPITAL_END"
            ambiguous <- TRUE
          } else if (grepl("^\\p{N}+(?:\\.\\p{N}+)*$", word, perl = TRUE)) {
            rule <- "S_NUMBER_OR_LIST"
            ambiguous <- TRUE
          } else if (number) {
            rule <- "S_NEXT_NUMBER"
            ambiguous <- TRUE
          } else if (closer) {
            rule <- "S_CLOSING_MARK"
            ambiguous <- TRUE
          } else if (upper && nzchar(word) && nchar(word) <= 3L) {
            rule <- "S_SHORT_WORD"
            ambiguous <- TRUE
          }

          # ChkTeX-inspired audit hint: a period followed by lowercase text may be non-terminal.
          prechar <- if (nzchar(before)) substr(before, nchar(before), nchar(before)) else ""
          if (lower && !grepl("[\\p{Lu}@.]", prechar, perl = TRUE)) flags <- c(flags, "CHK12-like")

        } else if (grepl("^\\.{2,}$", punct)) {
          rule <- "S_ELLIPSIS"
          ambiguous <- TRUE
        } else {
          rule <- "S_EXCLAMATION_QUESTION"
          ambiguous <- !can.start || closer || number
        }

        # ChkTeX-inspired uppercase-ending hint, independent of the boundary choice.
        if (grepl("\\p{Lu}{2}$", word, perl = TRUE) ||
            (punct != "." && grepl("\\p{Lu}$", word, perl = TRUE))) flags <- c(flags, "CHK13-like")
        ambiguous <- ambiguous || length(flags) > 0L

        # Preserve the original mandatory capital-or-number gate, even for known abbreviations.
        if (!can.start) choice <- "keep"
        if (inside.quote[i] && choice == "split") {
          choice <- "keep"
          rule <- "S_QUOTE_GROUP"
          flags <- c(flags, "inside-curly-quote")
          ambiguous <- TRUE
          if (mark) mark.positions <- c(mark.positions, end)
        }

        # Save evidence and unmarked context; anchor the record to the ORIGINAL punctuation position.
        evidence <- paste(c(paste0("prev=", word), paste0("next=", next.word), paste0("punct=", punct),
                            paste0("starter=", is.starter), paste0("capital=", upper), paste0("number=", number),
                            paste0("closer=", closer), unique(flags)), collapse = "; ")
        context <- substr(p, max(1L, pos - 70L), min(nchar(p), end + 70L))
        record(map.line[pos], map.column[pos], "sentence", rule, choice, if (choice == "split") "keep" else "split",
               ambiguous, evidence, context)

        # Only accepted boundaries contribute to sentence extraction.
        if (choice == "split") ends <- c(ends, end)
      }
    }

    # --- 7. Extract sentences and insert review markers -----------------------

    # The paragraph ends here regardless of punctuation. Use its terminal punctuation as the audit anchor, if any.
    end.pos <- regexpr("[.!?]+[\\)\\]\\}\u201d\u2019\"']*$", p, perl = TRUE)[1L]
    terminal <- end.pos > 0L
    if (!terminal) end.pos <- nchar(p)
    record(map.line[end.pos], map.column[end.pos], "sentence", "S_PARAGRAPH_END", "split", "", FALSE,
           paste0("Forced paragraph ending; terminal punctuation=", terminal),
           substr(p, max(1L, nchar(p) - 99L), nchar(p)))

    # A layout break and a sentence break can point to the same character.
    ends <- sort(unique(c(ends, nchar(p))))
    starts <- c(1L, utils::head(ends, -1L) + 1L)
    sentences <- trimws(substring(p, starts, ends))
    sentences.count <- sentences.count + length(sentences)

    # Markers are rendered last: they cannot affect dictionary checks, segmentation or audit coordinates.
    if (mark && length(mark.positions)) sentences <- .markOutput(p, ends, mark.positions, marker)
    # Collect paragraphs separately so each can be joined to the output in one pass.
    output[[paragraph]] <- c(if (paragraph > 1L) "", sentences)
  }

  # --- 8. Assemble the audit and summary --------------------------------------

  # Return a typed, zero-row data frame for empty input instead of NULL.
  log <- if (length(rows)) do.call(rbind, rows) else .emptyReflowAudit()
  log <- log[order(log$line, log$column, log$kind), , drop = FALSE]
  rownames(log) <- NULL

  # Compute summary counts BEFORE filtering the audit, so the counts always describe the entire run.
  summary <- list(paragraphs = length(groups), sentences = sentences.count, decisions = nrow(log),
                  ambiguous = sum(log$ambiguous), by_kind = table(log$kind), by_rule = table(log$rule),
                  dictionary_language = lang, dictionary_loaded = !is.null(dictionary),
                  paragraph.mode = paragraphs, indent.baseline = grouping$baseline,
                  paragraph.end.lines = vapply(groups, function(ids) utils::tail(ids, 1L), integer(1)))
  if (audit == "ambiguous") log <- log[log$ambiguous, , drop = FALSE]
  rownames(log) <- NULL

  text <- if (length(output)) unlist(output, use.names = FALSE) else character()
  list(text = text, audit = log, summary = summary)
}
