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
#' @param mark Add a review marker at ambiguous hyphen joins?
#' @param marker Non-empty, single-line character string inserted literally when `mark = TRUE`.
#' @param audit Which decisions to include in the audit table: `"all"` (default) or `"ambiguous"`.
#'   Ordinary whitespace joins and punctuation outside the existing sentence candidate pattern are not recorded.
#' @details At a physical wrap, remove the hyphen when the joined word is recognised and either fragment is rejected.
#'   Otherwise retain it and fuse the lines. Two recognised fragments with an unrecognised joined form are retained
#'   as a compound; other unresolved cases receive a marker if requested. Suspended forms keep their separating space.
#'   Inline hyphens and paragraph boundaries are preserved. Markers are inserted after sentence analysis.
#'
#'   The audit records both accepted and rejected sentence candidates, decisions at wrapped hyphens,
#'   paragraph-ending hyphens, and forced paragraph boundaries. Ambiguity flags are heuristic review signals,
#'   not probabilities of error. Sentence ambiguity does not affect the current segmentation or marker placement.
#'   The audit is independent of `mark`: neither its coordinates nor its context contain inserted markers.
#'
#'   Source coordinates are one-based physical line numbers and Unicode character columns in the input,
#'   before whitespace normalisation, joining, hyphen removal or marker insertion. Embedded newlines are
#'   expanded into physical lines first; tabs count as one character, not a visual tab stop.
#'   Sentence records point to the first character of the punctuation run, hyphen records to the original hyphen,
#'   and blank-paragraph records to the first non-whitespace character of the new paragraph.
#'   A forced paragraph ending without terminal punctuation points to its last character.
#'   Audit IDs have the form `line:column:kind` and refer to the unchanged input.
#'
#' @return A list with three components:
#'   \describe{
#'     \item{`text`}{Character vector of sentences, with one empty element between paragraphs.
#'       Whitespace is normalised and case is retained. Wrapped hyphens may be removed.}
#'     \item{`audit`}{Data frame with columns `id`, `paragraph`, `line`, `column`, `kind`, `rule`, `choice`,
#'       `alternative`, `ambiguous`, `evidence` and `context`. An empty alternative denotes a forced decision.
#'       Hyphen alternatives may contain several choices separated by ` | `. Context is unmarked.}
#'     \item{`summary`}{List containing counts of paragraphs, sentences, decisions and ambiguous decisions,
#'       counts by decision kind and rule, dictionary language and whether the dictionary was loaded.
#'       Counts include all recorded decisions even when `audit = "ambiguous"`.}
#'   }
#' @export
#' @examples
#' data(prose)
#' result <- reflow(prose[100:130])
#' writeLines(result$text)
#' result$audit
#' result$summary
reflow <- function(x, abbreviations = abbrevs(), lang = c("UK", "GB", "USA", "EN"),
                   mark = FALSE, marker = "!CHECK!", audit = c("all", "ambiguous")) {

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

  # Defer dictionary loading until a wrapped word actually needs checking.
  dictionary <- NULL
  result <- character()
  rows <- list()
  paragraph <- 0L
  sentences.count <- 0L

  # Append a decision to the audit without changing the text or the chosen action.
  # The closure uses the current paragraph number and the original source coordinates.
  record <- function(line, column, kind, rule, choice, alternative, ambiguous, evidence, context) {
    rows[[length(rows) + 1L]] <<- data.frame(
      id = paste(line, column, kind, sep = ":"), paragraph = paragraph, line = as.integer(line),
      column = as.integer(column), kind = kind, rule = rule, choice = choice, alternative = alternative,
      ambiguous = ambiguous, evidence = evidence, context = context, stringsAsFactors = FALSE)
    invisible(NULL)
  }

  # --- 2. Identify paragraphs and preserve original line numbers ---------------

  # Split into physical lines first, so blank lines and embedded newlines count in the source coordinates.
  text <- gsub("\r\n?", "\n", paste(enc2utf8(x), collapse = "\n"))
  physical <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  blank <- grepl("^\\h*$", physical, perl = TRUE)
  paragraphs <- unname(split(which(!blank), cumsum(blank)[!blank]))
  normalised <- trimws(gsub("[\\h\\v]+", " ", physical, perl = TRUE))

  # Likely sentence starters help distinguish terminal periods from abbreviations.
  starters <- c("I", "He", "She", "It", "We", "They", "You", "The", "This", "That", "These", "Those",
                "There", "Here", "Then", "However", "Nevertheless", "But", "And", "Moreover", "Therefore",
                "Thus", "Meanwhile", "Although", "When", "After", "Before", "If", "For", "In", "On", "At",
                "As", "A", "An", "What", "Who", "Why", "How", "Next", "Instead", "Finally")

  for (ids in paragraphs) {

    # --- 3. Reconstruct the paragraph and its source-coordinate map -----------

    # Retain physical line numbers even when whitespace-only lines are discarded.
    ids <- ids[nzchar(normalised[ids])]
    if (!length(ids)) next
    paragraph <- paragraph + 1L
    lines <- normalised[ids]
    columns <- lapply(physical[ids], .reflowColumns)

    # A paragraph break is mandatory; anchor it at the start of the new paragraph.
    if (paragraph > 1L) {
      record(ids[1L], columns[[1L]][1L], "paragraph", "P_BLANK", "split", "", FALSE,
             "Blank-line separator; paragraph boundary is mandatory.", substr(lines[1L], 1L, 70L))
    }

    # map.line[k] and map.column[k] locate character k of the reconstructed paragraph in the original input.
    # Inter-line spaces have NA coordinates; collapsed within-line spaces have NA columns.
    # Removed hyphens are deleted from both maps.
    p <- lines[1L]
    map.line <- rep.int(ids[1L], nchar(p))
    map.column <- columns[[1L]]
    mark.positions <- integer()

    # Fast path: when no line ends in a hyphen, join all lines and maps in one operation.
    if (!any(grepl("[-\u2010\u2011\u00ad]$", utils::head(lines, -1L), perl = TRUE))) {
      p <- paste(lines, collapse = " ")
      map.line <- unlist(lapply(seq_along(lines), function(j) {
        c(if (j > 1L) NA_integer_, rep.int(ids[j], nchar(lines[j])))
      }), use.names = FALSE)
      map.column <- unlist(lapply(seq_along(lines), function(j) {
        c(if (j > 1L) NA_integer_, columns[[j]])
      }), use.names = FALSE)
    } else {

      # --- 4. Resolve hyphens at physical line boundaries ---------------------

      for (j in seq.int(2L, length(lines))) {
        right <- lines[j]
        join <- " "
        hyphen <- substr(p, nchar(p), nchar(p))

        if (hyphen %in% c("-", "\u2010", "\u2011", "\u00ad")) {
          # Save the original hyphen coordinates and context BEFORE it can be removed.
          source.line <- utils::tail(map.line, 1L)
          source.column <- utils::tail(map.column, 1L)
          context <- paste0(substr(p, max(1L, nchar(p) - 64L), nchar(p)), " \u23ce ", substr(right, 1L, 65L))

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
        }

        # Append the next line and its corresponding original character positions.
        p <- paste0(p, join, right)
        map.line <- c(map.line, rep.int(NA_integer_, nchar(join)), rep.int(ids[j], nchar(right)))
        map.column <- c(map.column, rep.int(NA_integer_, nchar(join)), columns[[j]])
      }
    }

    # A paragraph-ending hyphen cannot be reconstructed across a blank line.
    if (grepl("[-\u2010\u2011\u00ad]$", p, perl = TRUE)) {
      record(utils::tail(map.line, 1L), utils::tail(map.column, 1L), "hyphen", "H_ORPHAN", "keep", "", TRUE,
             "No same-paragraph continuation; inspect the original text.", substr(p, max(1L, nchar(p) - 69L), nchar(p)))
      if (mark) mark.positions <- c(mark.positions, nchar(p))
    }

    # --- 5. Identify candidate sentence boundaries ----------------------------

    # Find potential endings, including trailing quotation marks or brackets, followed by whitespace.
    at <- gregexpr("[.!?]+[\\)\\]\\}\u201d\u2019\"']*(?=\\h+)", p, perl = TRUE)[[1L]]
    widths <- attr(at, "match.length")
    ends <- integer()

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

    ends <- c(ends, nchar(p))
    starts <- c(1L, utils::head(ends, -1L) + 1L)
    sentences <- trimws(substring(p, starts, ends))
    sentences.count <- sentences.count + length(sentences)

    # Markers are rendered last: they cannot affect dictionary checks, segmentation or audit coordinates.
    if (mark && length(mark.positions)) sentences <- .markOutput(p, ends, mark.positions, marker)
    if (length(result)) result <- c(result, "")
    result <- c(result, sentences)
  }

  # --- 8. Assemble the audit and summary --------------------------------------

  # Return a typed, zero-row data frame for empty input instead of NULL.
  log <- if (length(rows)) do.call(rbind, rows) else .emptyReflowAudit()
  log <- log[order(log$line, log$column, log$kind), , drop = FALSE]
  rownames(log) <- NULL

  # Compute summary counts BEFORE filtering the audit, so the counts always describe the entire run.
  summary <- list(paragraphs = paragraph, sentences = sentences.count, decisions = nrow(log),
                  ambiguous = sum(log$ambiguous), by_kind = table(log$kind), by_rule = table(log$rule),
                  dictionary_language = lang, dictionary_loaded = !is.null(dictionary))
  if (audit == "ambiguous") log <- log[log$ambiguous, , drop = FALSE]
  rownames(log) <- NULL

  list(text = result, audit = log, summary = summary)
}
