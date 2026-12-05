# Keep the public catalogue in pass order. Within a pass, rows follow the usual priority of the decisions.
.petalRows <- function(pass, descriptions) {
  data.frame(rule = names(descriptions), pass = pass, description = unname(descriptions), stringsAsFactors = FALSE)
}

.petal.registry <- local({
  rules <- rbind(
    .petalRows("paragraphs", c(
      P_BLANK = "Separate paragraphs at a blank physical line.",
      P_INDENT = "Start a paragraph at a sufficiently indented line.",
      P_INDENT_CASE = "Apply the case and preceding-punctuation gate to an indentation candidate.",
      P_HANGING = "In a hanging-indent document, start a paragraph at each line that returns to the baseline.",
      P_PAGE_GAP = "Treat a blank or form-feed gap as page layout within a paragraph.",
      P_INDENT_CHANGE = "Start a paragraph where indentation departs from the paragraph's second line.",
      P_PREFIX = "Start a paragraph where lines gain or lose the stripped prefix, such as an email quotation mark.",
      P_SIGNATURE = "In format=flowed text, keep the signature separator (dash, dash, space) on a line of its own.",
      P_QUOTE_DEPTH = "In format=flowed text, start a paragraph where the quote depth changes.",
      P_FLOWED = "In format=flowed text, start a paragraph after each fixed line, which has no trailing space."
    )),
    .petalRows("hyphens", c(
      H_ALTO = "Settle a wrap with the complete word recorded in ALTO OCR metadata (SUBS_CONTENT).",
      H_NUMBER_RANGE = "Keep the hyphen or en dash inside a numeric range.",
      H_DASH = "Leave a space after an en or em dash at a physical wrap.",
      H_BEFORE_PUNCT = "Keep a wrap hyphen and attach the punctuation that follows, as in pre-, peri- and post-war.",
      H_NONLEXICAL = "Leave a space when a wrap hyphen lacks alphabetic fragments.",
      H_SOFT = "Remove a discretionary soft hyphen before joining the fragments.",
      H_NONBREAKING = "Keep a non-breaking hyphen and join the fragments.",
      H_EXACT_ENTRY = "Count a hyphenated spelling as known only if the dictionary lists it, not merely its parts.",
      H_DIALECTS = "Compare the spelling evidence with the other English dictionary and flag disagreement.",
      H_SUSPENDED = "Leave a space in a suspended compound such as first- and second-order.",
      H_ATTESTED_JOIN = "Use the joined spelling attested elsewhere in the input.",
      H_ATTESTED_HYPHEN = "Use the hyphenated spelling attested elsewhere in the input.",
      H_BOTH_ATTESTED = "Keep the hyphen when both spellings occur intact.",
      H_BOTH_ATTESTED_PREFER_JOINED = "Prefer the more frequent joined spelling when both occur intact.",
      H_CAPITAL = "Keep the hyphen before a capitalised fragment.",
      H_JOIN_ONLY = "Remove the hyphen when only the joined spelling is recognised.",
      H_JOIN_FRAGMENT = "Join a recognised word if at least one of its fragments is unrecognised.",
      H_BOTH_VALID = "Keep the hyphen when the dictionary accepts both complete spellings.",
      H_HYPHEN_VALID = "Keep a recognised hyphenated spelling.",
      H_JOIN_UNKNOWN_HYPHEN = "Keep the hyphen when the joined word is known and the hyphenated spelling is unclear.",
      H_JOIN_UNKNOWN_HYPHEN_DROP = "Use the recognised joined word when hyphenated evidence is unknown.",
      H_COMPOUND = "Keep a potential compound made of two recognised words.",
      H_PATTERN = "Use a hyphenation-pattern break point as weak evidence for dehyphenation.",
      H_SUFFIX = "Use a familiar suffix as weak evidence for dehyphenation.",
      H_UNKNOWN = "Fuse the physical lines with the hyphen when the spellings are inconclusive.",
      H_ORPHAN = "Flag a paragraph-final hyphen with no continuation."
    )),
    .petalRows("joins", c(
      J_FLOWED = "Join format=flowed soft breaks exactly, without word repairs; with DelSp, without a space.",
      J_PUNCT = "Join without a space beside certain brackets or punctuation.",
      J_UNMARKED_WORD = "Check whether a line break without a hyphen falls inside a word.",
      J_UNMARKED_WORD_FUSE = "Join a recognised word without a hyphen if the dictionary rejects a fragment."
    )),
    .petalRows("layout", c(
      J_LIST_LINES = "Keep each line of a short paragraph without terminal punctuation, such as a list, apart.",
      J_JOHNFLUX = "Flag a physical boundary suggested by indentation, punctuation or a quotation.",
      J_JOHNFLUX_SPLIT = "Turn a layout hint into an output line break.",
      J_STRUCTURE = "Flag likely tables, grammar, numbered headings or page footers."
    )),
    .petalRows("sentences", c(
      S_URL_EMAIL = "Protect internal punctuation in URLs and email addresses.",
      S_DOI = "Protect internal punctuation in a bare DOI.",
      S_DECIMAL = "Keep full stops inside decimal numbers and dotted versions.",
      S_FOLLOWING_PUNCT = "Keep a candidate with immediately following punctuation.",
      S_SEPARATED_CLOSER = "Keep a full stop with a separated closing bracket.",
      S_DOTTED_INITIAL = "Protect intermediate dots in contiguous initials.",
      S_ABBREVIATION_INTERNAL = "Protect intermediate dots in known abbreviations.",
      S_EMBEDDED_DOT = "Keep a full stop embedded in a token such as a filename.",
      S_DOUBLE_SPACE = "End a sentence at two spaces after terminal punctuation when the input uses that convention.",
      S_ORTHOGRAPHIC = "Treat a capital seen in lowercase elsewhere, never mid-sentence, as a likely sentence starter.",
      S_DIALOGUE_TAG = "Keep a reporting tag with the quotation it follows.",
      S_ELLIPSIS = "Use a familiar sentence starter to decide a break after an ellipsis.",
      S_ELLIPSIS_BEFORE_CAPITAL = "Allow a break after an ellipsis before a less familiar capitalised word.",
      S_TITLE = "Keep a title with the name it introduces.",
      S_REFERENCE = "Use the following token to distinguish a reference label from a sentence ending.",
      S_CONNECTIVE = "Keep a connective abbreviation with the words it introduces.",
      S_SCIENTIFIC_ABBREVIATION = "Keep a formula such as n. sp. across a line break.",
      S_MONTH = "Use dates, familiar starters and closers to interpret a month abbreviation.",
      S_MONTH_BEFORE_CAPITAL = "Allow a break after a month form before a capital when date evidence is weak.",
      S_DEGREE_END = "Recognise a possible sentence ending after a degree someone attained.",
      S_INITIAL = "Distinguish a personal initial from a terminal letter by the following token.",
      S_DOTTED = "Use the following token to decide whether a dotted acronym ends the sentence.",
      S_ABBREVIATION = "Use following context to decide whether a flexible abbreviation ends the sentence.",
      S_LIST_LABEL = "Keep a physical line's leading number with its list item.",
      S_NUMBER_OR_LIST = "Use the following token to distinguish a number from a sentence-ending marker.",
      S_NUMBER_OR_LIST_WEAK = "Allow a break after a number before a follower that is not lowercase.",
      S_LOWERCASE = "Keep a full stop before lowercase text and record the uncertain boundary.",
      S_LOWERCASE_AT_WRAP = "Infer a lowercase sentence start from a physical wrap or a standalone i.",
      S_MISSING_SPACE = "Infer a break after adjacent terminal punctuation and text.",
      S_MISSING_SPACE_BEFORE_CAPITAL = "Infer a break after a full stop without a space before a capital.",
      S_EXCLAMATION_QUESTION = "Allow a question or exclamation mark to end a sentence before lowercase text.",
      S_CAPITAL_END = "Review a full stop after a word ending in consecutive capitals.",
      S_NEXT_NUMBER = "Review a full stop followed by a number.",
      S_CLOSING_MARK = "Review a possible boundary beside a closing quotation mark or bracket.",
      S_SHORT_WORD = "Review a possible sentence ending after a short word.",
      S_DEFAULT = "Use a following capital as ordinary evidence of a sentence start.",
      S_NEXT_NOT_CAPITAL = "Keep text together when the follower supplies no ordinary evidence of a start.",
      S_CHKTEX_12 = "Flag potentially non-terminal abbreviation or lowercase spacing.",
      S_CHKTEX_13 = "Flag a potentially terminal capital ending.",
      S_PARENTHETICAL = "Keep a candidate within balanced brackets with the surrounding sentence.",
      S_QUOTE_GROUP = "Keep the interior of a balanced quotation together when requested.",
      S_PARAGRAPH_END = "Close the paragraph and record its final source position."
    )),
    .petalRows("review", c(M_REVIEW_MARKERS = "Insert review labels after all decisions are complete."))
  )

  # Put each option-dependent petal into its preset. Extra petals inherit a prerequisite when one is listed.
  rules$policy <- "standard"
  presets <- list(
    "blank or both paragraphs" = "P_BLANK",
    "indent or both paragraphs" = c("P_INDENT", "P_INDENT_CASE", "P_HANGING"),
    "prefix" = "P_PREFIX",
    "flowed" = c("P_SIGNATURE", "P_QUOTE_DEPTH", "P_FLOWED", "J_FLOWED"),
    "indent paragraphs" = "P_PAGE_GAP",
    "repair.unmarked" = "J_UNMARKED_WORD",
    "audit or johnflux layout" = "J_JOHNFLUX",
    "johnflux layout" = "J_JOHNFLUX_SPLIT",
    "group.quotes" = "S_QUOTE_GROUP",
    "mark" = "M_REVIEW_MARKERS",
    "aggressive" = c("H_BOTH_ATTESTED_PREFER_JOINED", "H_JOIN_FRAGMENT", "H_JOIN_UNKNOWN_HYPHEN_DROP", "H_PATTERN",
                     "H_SUFFIX", "J_UNMARKED_WORD_FUSE", "S_ORTHOGRAPHIC", "S_ELLIPSIS_BEFORE_CAPITAL",
                     "S_MONTH_BEFORE_CAPITAL", "S_DEGREE_END", "S_NUMBER_OR_LIST_WEAK", "S_LOWERCASE_AT_WRAP",
                     "S_MISSING_SPACE_BEFORE_CAPITAL")
  )
  for (policy in names(presets)) rules$policy[match(presets[[policy]], rules$rule)] <- policy

  # Refinements keep their established audit ID. Their own petal name appears in the audit evidence.
  parents <- c(H_BOTH_ATTESTED_PREFER_JOINED = "H_BOTH_ATTESTED", H_JOIN_UNKNOWN_HYPHEN_DROP = "H_JOIN_UNKNOWN_HYPHEN",
               J_UNMARKED_WORD_FUSE = "J_UNMARKED_WORD", J_JOHNFLUX_SPLIT = "J_JOHNFLUX",
               S_ELLIPSIS_BEFORE_CAPITAL = "S_ELLIPSIS", S_MONTH_BEFORE_CAPITAL = "S_MONTH",
               S_NUMBER_OR_LIST_WEAK = "S_NUMBER_OR_LIST", S_LOWERCASE_AT_WRAP = "S_LOWERCASE",
               S_MISSING_SPACE_BEFORE_CAPITAL = "S_MISSING_SPACE")
  rules$requires <- unname(parents[rules$rule])
  rules$requires[is.na(rules$requires)] <- ""
  rules$audit <- rules$rule
  child <- nzchar(rules$requires)
  rules$audit[child] <- rules$requires[child]
  # Evidence petals contribute to another rule's row. Review markers are rendered after decisions are recorded.
  rules$audit[rules$rule %in% c("M_REVIEW_MARKERS", "S_CHKTEX_12", "S_CHKTEX_13", "S_ORTHOGRAPHIC",
                                "H_EXACT_ENTRY", "H_DIALECTS")] <- ""
  rules$required <- rules$rule == "S_PARAGRAPH_END"
  rules
})

# Resolve an explicit selection of petal names or pass names into positions in the catalogue.
.petalSelection <- function(x, argument, registry) {
  if (is.null(x)) x <- character()
  if (!is.character(x) || anyNA(x) || any(!nzchar(x))) {
    stop(argument, " must contain petal or pass names.", call. = FALSE)
  }
  unknown <- setdiff(x, c(registry$rule, registry$pass))
  if (length(unknown)) stop("Unknown petal or pass in ", argument, ": ", paste(unknown, collapse = ", "), call. = FALSE)
  registry$rule %in% x | registry$pass %in% x
}

# Resolve the policy once per call. Parents precede their refinements in the catalogue.
.activePetals <- function(aggressive = TRUE, paragraphs = "blank", repair.unmarked = TRUE, layout = "audit",
                          group.quotes = FALSE, mark = FALSE, include = character(), exclude = character(),
                          prefix = FALSE, flowed = FALSE) {
  registry <- .petal.registry
  settings <- c(
    standard = TRUE, aggressive = aggressive,
    "blank or both paragraphs" = paragraphs != "indent", "indent or both paragraphs" = paragraphs != "blank",
    "indent paragraphs" = paragraphs == "indent", "repair.unmarked" = repair.unmarked,
    "audit or johnflux layout" = layout != "ignore", "johnflux layout" = layout == "johnflux",
    "group.quotes" = group.quotes, mark = mark, prefix = prefix, flowed = flowed
  )
  included <- .petalSelection(include, "include", registry)
  excluded <- .petalSelection(exclude, "exclude", registry)
  if (any(registry$rule[registry$required] %in% exclude)) {
    stop("Required petal S_PARAGRAPH_END cannot be excluded. To skip sentence rules, exclude the sentences pass.",
         call. = FALSE)
  }
  excluded[registry$required] <- FALSE

  # An explicitly included refinement can activate its prerequisite. Exclusion takes precedence at either level.
  parent <- match(registry$requires, registry$rule)
  dependent <- which(!is.na(parent))
  for (i in rev(dependent)) {
    if (included[i] && !excluded[i]) included[parent[i]] <- TRUE
  }
  active <- (unname(settings[registry$policy]) | included) & !excluded
  for (i in dependent) active[i] <- active[i] && active[parent[i]]
  structure(active, names = registry$rule)
}

#' Catalogue the petals used by reflow
#'
#' A petal is a named rule in one pass of [reflow()]. Use the names in `include`
#' or `exclude` to change the selection for a call.
#'
#' @return A data frame in execution order with the petal name (`rule`), its
#'   `pass`, whether it is active under default arguments (`default`), and
#'   whether it is `required`. The `policy` gives the controlling preset and
#'   `requires` names a prerequisite when there is one. The `audit` column
#'   gives the corresponding audit label, and `description` explains the rule.
#' @export
#' @examples
#' subset(allRules(), pass == "sentences")
allRules <- function() {
  rules <- .petal.registry
  rules$default <- unname(.activePetals())
  rules[c("rule", "pass", "default", "required", "policy", "requires", "audit", "description")]
}
