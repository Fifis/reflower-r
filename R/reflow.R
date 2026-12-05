#' Reflow hard-wrapped text into sentences
#'
#' Join physical lines within each paragraph, then infer sentence boundaries
#' from punctuation and nearby text. Abbreviation classes and likely sentence
#' starters help distinguish non-terminal periods.
#'
#' @param x Character vector of physical lines, or a string containing newlines. An `alto.hyphens` attribute, as
#'   set by [readAlto()], supplies the complete words of hyphenated line endings: a data frame with the element
#'   number of the line (`line`) and the word (`subs.content`).
#' @param abbreviations Editable abbreviation classes from [abbrevs()]. Use
#'   [learnAbbreviations()] to suggest forms for manual addition to a class.
#' @param lang Dictionary language. `UK`, `GB` and `EN` select British English; `USA` selects American English.
#'   Only the first supplied value is used. Dictionaries are loaded only for wrapped words that need checking.
#' @param mark Add review markers at ambiguous hyphen, paragraph, joining and layout decisions?
#'   Paragraph markers follow the preceding physical line, including at the end of an inferred paragraph.
#'   With `group.quotes = TRUE`, markers also flag sentence boundaries kept inside speech.
#' @param marker Non-empty, single-line character string inserted literally when `mark = TRUE`.
#' @param audit Which decisions to include in the audit table: `"all"` (default) or `"ambiguous"`.
#'   Ordinary whitespace joins are omitted. Sentence decisions include internal punctuation such as decimal points.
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
#' @param group.quotes Keep sentences within balanced quotations together. Handles nested curly and straight quotes.
#' @param aggressive Enable the petals that use weaker evidence, such as a familiar suffix or a capital
#'   after an ellipsis. Use `FALSE` to start with a more conservative selection.
#' @param include Character vector of petal or pass names to enable after selecting the presets.
#'   Including a refinement also enables its prerequisite. See [allRules()] for the catalogue.
#' @param exclude Character vector of petal or pass names to disable. Exclusion takes priority over
#'   inclusion and also disables dependent petals. The required `S_PARAGRAPH_END` petal closes each paragraph.
#' @param dictionary `NULL` to use the bundled Hunspell dictionary for `lang`, or a vectorised function that
#'   returns `TRUE`, `FALSE` or `NA` (unknown) for every word it is given, such as [dictionary()] or [wordlist()].
#'   Without `hunspell` and without a custom recogniser, visible wrap hyphens receive unknown verdicts with a
#'   warning, and unmarked word splits keep their space.
#' @param overrides Named character vector of choices that replace the rules' own choices. Names are audit IDs
#'   from an earlier run on the same input, as in `c("2:6:sentence" = "keep")`. Sentence, paragraph and layout
#'   decisions accept `split` or `keep`; hyphens accept `drop`, `retain` or `space`; joins accept `retain` or
#'   `space`. A blank-line separator and a paragraph ending accept only `split`, and an orphan hyphen only `keep`.
#'   Unknown or obsolete IDs are an error. Overridden rows carry the rule `OVERRIDE`, with the original rule and
#'   choice at the start of their evidence. A changed paragraph or join can remove later candidates, so inspect a
#'   fresh audit before reusing further overrides.
#' @param details Return the full list described below? `FALSE` returns only the output lines, with the audit
#'   attached as the attribute `"audit"`. Use [audit()] to extract the audit from either form.
#' @param prefix `NULL`, or a literal string such as `"> "` or `"# "` that marks quoted or commented lines, as in
#'   GNU fmt's `--prefix`. The prefix, optionally after leading whitespace, is removed before analysis and restored
#'   on every output line of a prefixed paragraph. A line holding only the prefix, without its trailing spaces, counts
#'   as blank. The `P_PREFIX` petal starts a paragraph where lines gain or lose the prefix.
#' @param flowed Is the input `text/plain; format=flowed` (RFC 3676), as sent by many mail clients? Then a line
#'   ending in a space is flowed: its break is soft and joins without word repairs. Any other line is fixed and ends
#'   its paragraph. Leading `>` marks give the quote depth, which also ends a paragraph when it changes; quoted
#'   paragraphs are reflowed and re-quoted with the same number of marks. One space-stuffing space after the marks is
#'   removed, and the signature separator `-- ` stays on a line of its own. Cannot be combined with `prefix`.
#' @param delsp With `flowed = TRUE`, the message parameter `DelSp=yes`: the trailing space of a flowed line was
#'   added for the break, so soft breaks join without a space.
#' @param warn Announce ambiguous decisions with a single warning that counts them and names the most frequent
#'   rules? The warning does not change the text or the audit.
#' @details At a physical wrap, compare intact spellings elsewhere in the input and consult the dictionary for the
#'   joined word, the hyphenated word and each fragment. Ordinary visible hyphens receive a review marker when
#'   requested, even when the evidence favours one spelling. Suspended forms and prose dashes keep their space.
#'   Numeric ranges keep their dash without a space. Inline hyphens and paragraph boundaries are preserved.
#'   Markers are inserted after sentence analysis.
#'
#'   A wrap next to punctuation can join without a space. The `J_UNMARKED_WORD_FUSE` petal joins an unmarked
#'   word when the dictionary recognises the joined spelling and rejects at least one fragment.
#'   Its default policy uses `repair.unmarked` and `aggressive`. A missing dictionary leaves the space in place.
#'   Possible headings, grammar lines, tables and page footers are flagged in the audit for review.
#'
#'   A month abbreviation followed by a plausible day or year stays with the date, as in `Jan. 31`.
#'   A preceding day favours keeping the text together before a bare capital, as in `12 Sept. London edition`.
#'   Common sentence starters and closing marks favour a split. The `S_MONTH_BEFORE_CAPITAL` refinement lets
#'   a bare capital tip a weak decision, which is recorded under the parent audit rule `S_MONTH`.
#'
#'   Keep sentence punctuation inside balanced brackets with the surrounding sentence. Spaced ellipses are
#'   treated as one punctuation run. Full stops inside decimal numbers and recognised identifiers stay intact.
#'   A line-leading list number stays with its item, and superscript footnote numbers stay with their punctuation.
#'
#'   A paragraph of at least two lines with no terminal punctuation, each of at most six words, is treated as a list:
#'   the `J_LIST_LINES` petal keeps each line apart. When most runs of two or more spaces between words follow
#'   terminal punctuation, the input is taken to use two spaces between sentences, and the `S_DOUBLE_SPACE` petal
#'   ends a sentence at such a gap. The `S_ORTHOGRAPHIC` petal learns from the whole input which capitalised words
#'   also occur in lowercase but never capitalised mid-sentence, and treats them as likely sentence starters after
#'   initials, abbreviations, ellipses and numbers, though not after titles.
#'
#'   Indentation also shapes paragraphs. The `P_INDENT_CHANGE` petal takes a paragraph's second line as its body
#'   indentation and starts a new paragraph where a later line departs from it by at least `indent.min` columns; the
#'   first line may differ, as with a first-line or hanging indent. In `"indent"` and `"both"` modes, `P_HANGING`
#'   recognises a hanging-indent document, such as a bibliography, and starts a paragraph at each line that returns to
#'   the baseline instead of at each indented line.
#'
#'   Further hyphen evidence: `H_ALTO` follows ALTO metadata, which settles a wrap outright. `H_BEFORE_PUNCT` keeps a
#'   hyphen followed by punctuation, as in `pre-, peri- and post-war`. `H_EXACT_ENTRY` treats a hyphenated spelling
#'   as unknown when Hunspell accepts it only because its parts are words. `H_DIALECTS` adds the verdicts of the other
#'   English dictionary to the evidence and notes disagreement. `H_PATTERN` reads the LibreOffice hyphenation patterns
#'   (`hyph_en_GB.dic` or `hyph_en_US.dic`, installed by `data-raw/build-dictionaries.R`) and treats a break they
#'   allow as weak evidence of a discretionary hyphen. Without the pattern files, the evidence is `NA`.
#'
#'   Petals run in pass order. An earlier applicable rule can settle a decision before a later one is considered.
#'   The passes are `paragraphs`, `hyphens`, `joins`, `layout`, `sentences` and `review`. Even when excluding a pass,
#'   reflow still assembles the text, maps source positions and closes each paragraph.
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
#' @return With `details = TRUE`, a list with six components:
#'   \describe{
#'     \item{`text`}{Character vector of output lines, usually sentences, with one empty element between paragraphs.
#'       Whitespace is normalised and case is retained. Wrapped hyphens may be removed.}
#'     \item{`audit`}{Data frame with columns `id`, `paragraph`, `line`, `column`, `kind`, `rule`, `choice`,
#'       `alternative`, `ambiguous`, `evidence` and `context`. An empty alternative denotes a forced decision.
#'       Hyphen alternatives may contain several choices separated by ` | `. Context is unmarked.}
#'     \item{`summary`}{List containing counts of paragraphs, output lines (`sentences`), and audit decisions,
#'       counts by decision kind and rule, dictionary language and whether the dictionary was loaded.
#'       `paragraph.mode`, `indent.baseline` and `paragraph.end.lines` describe the chosen paragraph grouping.
#'       `double.space` reports whether the input appears to use two spaces between sentences.
#'       Counts include all recorded decisions even when `audit = "ambiguous"`.}
#'     \item{`paragraphs`}{Character vector with one reconstructed paragraph per element, after joining and word
#'       repair but before sentence segmentation and marker insertion.}
#'     \item{`input`}{Character vector of physical input lines after embedded line breaks have been expanded.
#'       Audit line numbers refer to its elements.}
#'     \item{`wrap.profile`}{Line-width diagnostics of the input from [wrapProfile()].}
#'   }
#'   With `details = FALSE`, the character vector `text` with the audit table as its `"audit"` attribute.
#' @export
#' @examples
#' data(prose)
#' result <- reflow(prose[100:130])
#' writeLines(result$text)
#' result$audit
#' result$summary
#' indented <- c("    A paragraph starts here", "and continues here.", "    This starts another paragraph.")
#' writeLines(reflow(indented, paragraphs = "indent")$text)
#'
#' # Keep the passage after "T." together by overriding the sentence decision found in a first run.
#' x <- c("I met Prof. John C.", "Nash. He was driving a Ford model T.", "That was unexpected.")
#' first <- reflow(x)
#' id <- first$audit$id[first$audit$rule == "S_INITIAL" & grepl("next=That", first$audit$evidence)]
#' writeLines(reflow(x, overrides = setNames("keep", id), details = FALSE))
reflow <- function(x, abbreviations = abbrevs(), lang = c("UK", "GB", "USA", "EN"),
                   mark = FALSE, marker = "!CHECK!", audit = c("all", "ambiguous"),
                   paragraphs = c("blank", "indent", "both"), indent.min = 2L, indent.base = NULL,
                   indent.capital = c("prefer", "required", "ignore"), tab.width = 8L,
                   repair.unmarked = TRUE, layout = c("audit", "johnflux", "ignore"), group.quotes = FALSE,
                   aggressive = TRUE, include = character(), exclude = character(),
                   dictionary = NULL, overrides = NULL, details = TRUE, warn = FALSE, prefix = NULL,
                   flowed = FALSE, delsp = FALSE) {

  # 1. Validate options and prepare the per-call dictionary and audit.
  if (!is.character(x) || anyNA(x)) stop("x must be character without NA.")
  # Save the ALTO metadata before pasting drops attributes. readAlto() supplies one element per physical
  # line, so the join pass can look up the complete word by its original line number.
  alto <- attr(x, "alto.hyphens", exact = TRUE)
  if (!is.null(alto) && !(is.data.frame(alto) && all(c("line", "subs.content") %in% names(alto)))) {
    stop("The alto.hyphens attribute must be a data frame with columns line and subs.content.")
  }
  # Resolve the selected language to the name used by the bundled dictionary files.
  lang <- lang[1L]
  if (!is.character(lang) || length(lang) != 1L || is.na(lang) || !lang %in% c("UK", "GB", "USA", "EN")) {
    stop("lang must be UK, GB, USA or EN.")
  }
  lang <- if (lang == "USA") "en_US" else "en_GB"

  # Review labels are literal strings on a single output line.
  if (!is.logical(mark) || length(mark) != 1L || is.na(mark)) stop("mark must be TRUE or FALSE.")
  if (!is.character(marker) || length(marker) != 1L || is.na(marker) || !nzchar(marker) || grepl("[\r\n]", marker)) {
    stop("marker must be a nonempty, single-line character string.")
  }
  marker <- enc2utf8(marker)

  # Match named policies and check the switches and visual column settings they use.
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
  if (!is.logical(aggressive) || length(aggressive) != 1L || is.na(aggressive)) {
    stop("aggressive must be TRUE or FALSE.")
  }
  if (!is.logical(details) || length(details) != 1L || is.na(details)) stop("details must be TRUE or FALSE.")
  if (!is.logical(warn) || length(warn) != 1L || is.na(warn)) stop("warn must be TRUE or FALSE.")
  if (!is.null(prefix) && (!is.character(prefix) || length(prefix) != 1L || is.na(prefix) || !nzchar(prefix) ||
                           grepl("[\r\n]", prefix))) {
    stop("prefix must be NULL or a nonempty, single-line character string.")
  }
  if (!is.logical(flowed) || length(flowed) != 1L || is.na(flowed)) stop("flowed must be TRUE or FALSE.")
  if (!is.logical(delsp) || length(delsp) != 1L || is.na(delsp)) stop("delsp must be TRUE or FALSE.")
  if (delsp && !flowed) stop("delsp applies only to format=flowed text: set flowed = TRUE.")
  if (flowed && !is.null(prefix)) stop("Use either prefix or flowed: format=flowed text handles its own quote marks.")
  # A custom recogniser replaces the bundled dictionary. Its verdicts are checked when it is first queried.
  if (!is.null(dictionary) && !is.function(dictionary)) {
    stop("dictionary must be NULL or a function returning TRUE, FALSE or NA for each word.")
  }
  # Check the names and choices of the overrides now; IDs that match no decision are reported after the run.
  overrides <- .checkOverrides(overrides)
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

  # Resolve the presets and individual petal selections once before running the passes.
  petals <- .activePetals(aggressive, paragraphs, repair.unmarked, layout, group.quotes, mark, include, exclude,
                          prefix = !is.null(prefix), flowed = flowed)
  mark.reviews <- petals[["M_REVIEW_MARKERS"]]
  # Share the dictionary and audit across paragraphs. Load the dictionary on the first enabled lexical check.
  custom.dictionary <- !is.null(dictionary)
  dictionary <- .newReflowDictionary(lang, petals[["J_UNMARKED_WORD"]], dictionary)
  # Pass three lookups to the join pass: exact hyphenated spellings, the other dialect's verdicts and
  # allowed break points. The active petals decide which lookups to use. Optional resources load on demand.
  support <- list(entry = dictionary$entry, dialect = dictionary$dialect, pattern = .newReflowHyphenation(lang))
  # The audit also applies the user's overrides: each recorded decision returns the choice to carry out.
  decisions <- .newReflowAudit(overrides)

  # 2. Choose paragraphs from the physical input before repairing any words.
  # Convert Windows CRLF and bare CR to newlines, then expand embedded line breaks into physical lines.
  text <- gsub("\r\n?", "\n", paste(enc2utf8(x), collapse = "\n"))
  physical <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  # Keep the original text for the detailed result and width profile. The working lines can lose their prefixes.
  original <- physical

  # Read the sender's format=flowed signals before normalisation trims the spaces that mark soft breaks.
  flowed.info <- NULL
  if (flowed) {
    # ^>+ counts consecutive quote marks from the first column. regexpr() returns a match length of -1
    # for an unquoted line, so clamp that to zero before looking after the marks.
    marks <- pmax(attr(regexpr("^>+", physical), "match.length"), 0L)
    content <- substring(physical, marks + 1L)
    # Ignore one space added by the sender to protect leading characters. Test for the exact signature
    # separator first, because its final space must not make it a flowed line.
    content <- ifelse(startsWith(content, " "), substring(content, 2L), content)
    signature <- content == "-- "
    flowed.info <- list(depth = marks, soft = endsWith(content, " ") & !signature, signature = signature,
                        delsp = delsp)
    # Mask the quote marks with spaces in the working lines to keep the audit columns aligned.
    for (i in which(marks > 0L)) substr(physical[i], 1L, marks[i]) <- strrep(" ", marks[i])
  }

  # Mask a literal quotation or comment prefix before indentation and sentence analysis.
  prefixed <- NULL
  if (!is.null(prefix)) {
    # \Q...\E treats the prefix as literal text. ^\h* allows indentation before it. The optional second
    # branch ends at $, so a bare > matches an empty quoted line without matching >word.
    bare <- sub("\\s+$", "", prefix, perl = TRUE)
    alternative <- if (nzchar(bare) && bare != prefix) paste0("|\\Q", bare, "\\E$")
    pattern <- paste0("^\\h*(?:\\Q", prefix, "\\E", alternative, ")")
    at <- regexpr(pattern, physical, perl = TRUE)
    prefixed <- at > 0L

    # The match starts at column one, so its length gives the last matched column. [^\h] finds the first
    # prefix character after indentation. Replacing just that range with spaces keeps audit columns aligned.
    ends <- attr(at, "match.length")
    starts <- regexpr("[^\\h]", physical, perl = TRUE)
    for (i in which(prefixed)) {
      substr(physical[i], starts[i], ends[i]) <- strrep(" ", ends[i] - starts[i] + 1L)
    }
  }

  # Keep the raw lines for indentation and audit coordinates. In the working copy, \h and \v match runs of
  # horizontal or vertical whitespace. Collapse each run to a single space, then trim the line ends.
  normalised <- trimws(gsub("[\\h\\v]+", " ", physical, perl = TRUE))
  grouping <- .reflowParagraphs(physical, normalised, indent.min, indent.base, indent.capital, tab.width,
                                decisions$record, petals, decisions$resolve, prefixed, flowed.info)
  groups <- grouping$groups

  # Count intact spellings across all paragraphs on demand, using the original lines before any repairs.
  count.intact <- .newReflowSpellingCounts(normalised, groups)

  # Gather document-wide evidence for the sentence rules: whether two spaces separate sentences in the source,
  # and the orthography of each word type, read from the paragraphs as grouped but not yet repaired.
  spacing <- .doubleSpaceConvention(physical)
  double.space <- petals[["S_DOUBLE_SPACE"]] && spacing$active
  orthography <- if (petals[["S_ORTHOGRAPHIC"]]) {
    .orthographicContext(vapply(groups, function(ids) paste(normalised[ids], collapse = " "), character(1)))
  }

  # Paragraph review labels belong after the earlier physical line. Its output position is known after joining.
  review.lines <- if (mark.reviews && length(grouping$review.lines)) seq_along(physical) %in% grouping$review.lines
  output <- vector("list", length(groups))
  # Keep each reconstructed paragraph, before segmentation and markers, for the detailed result.
  paragraph.texts <- character(length(groups))
  sentences.count <- 0L
  # Join and sentence rules report decisions within the paragraph currently being processed.
  record <- function(...) decisions$record(..., paragraph.number = paragraph)

  for (paragraph in seq_along(groups)) {
    ids <- groups[[paragraph]]

    # 3. Join lines and repair split words within the chosen paragraph. The join stage maps every retained
    # character back to its physical line and column, including punctuation moved by a repair.
    joined <- .reflowJoins(physical[ids], normalised[ids], ids, tab.width, dictionary$lookup, record,
                           dictionary$can.repair.unmarked, count.intact, petals, support, alto, flowed.info)
    paragraph.texts[paragraph] <- joined$text

    # 4. Find sentence endings in the joined text, using the map to audit the original punctuation.
    boundaries <- .reflowSentences(joined$text, joined$map.line, joined$map.column, joined$layout.ends,
                                   abbreviations, record, petals, double.space, orthography)

    # 5. Render review markers after all decisions. Punctuation inside a label cannot affect a rule.
    positions <- if (mark.reviews) {
      c(joined$review.positions, .reflowReviewPositions(joined$map.line, ids[review.lines[ids]]),
        boundaries$review.positions)
    } else {
      integer()
    }
    sentences <- .renderReflowParagraph(joined$text, boundaries$ends, positions, marker)
    sentences.count <- sentences.count + length(sentences)
    # Use the first physical line to decide whether to restore the prefix. P_PREFIX normally separates
    # prefixed and unprefixed passages, so each output line of a quoted paragraph gets the same prefix.
    if (!is.null(prefixed) && prefixed[ids[1L]]) sentences <- paste0(prefix, sentences)
    # Put back the quote depth of the paragraph's first line. Restore the signature's trailing space
    # after rendering, because ordinary whitespace normalisation trims it.
    if (!is.null(flowed.info)) {
      if (length(ids) == 1L && flowed.info$signature[ids[1L]]) sentences <- "-- "
      depth <- flowed.info$depth[ids[1L]]
      if (depth > 0L) sentences <- paste0(strrep(">", depth), " ", sentences)
    }
    # Add an empty separator before each paragraph after the first.
    output[[paragraph]] <- c(if (paragraph > 1L) "", sentences)
  }

  # 6. Summarise all decisions before applying the user's audit filter.
  log <- decisions$collect()
  summary <- list(paragraphs = length(groups), sentences = sentences.count, decisions = nrow(log),
                  ambiguous = sum(log$ambiguous), by_kind = table(log$kind), by_rule = table(log$rule),
                  dictionary_language = if (custom.dictionary) "custom" else lang,
                  dictionary_loaded = dictionary$loaded(),
                  paragraph.mode = paragraphs, indent.baseline = grouping$baseline,
                  paragraph.end.lines = vapply(groups, function(ids) utils::tail(ids, 1L), integer(1)),
                  double.space = spacing$active)
  # Announce ambiguous decisions once per call, with the three most frequent rules among them.
  if (warn && summary$ambiguous > 0L) {
    rules <- sort(table(log$rule[log$ambiguous]), decreasing = TRUE)
    top <- utils::head(rules, 3L)
    warning("reflow() made ", summary$ambiguous, " ambiguous decision", if (summary$ambiguous > 1L) "s", " (",
            paste0(names(top), ": ", top, collapse = ", "), if (length(rules) > 3L) ", ...", "). ",
            "Inspect audit(result), or set mark = TRUE to label them in the text.", call. = FALSE)
  }
  if (audit == "ambiguous") log <- log[log$ambiguous, , drop = FALSE]
  rownames(log) <- NULL

  text <- if (length(output)) unlist(output, use.names = FALSE) else character()
  # The plain form carries its audit as an attribute, so that audit() and overrides still have the IDs.
  if (!details) return(structure(text, audit = log))
  list(text = text, audit = log, summary = summary, paragraphs = paragraph.texts, input = original,
       wrap.profile = wrapProfile(original))
}
