# Empty audit table with the same column types as a populated table.
.emptyReflowAudit <- function() {
  data.frame(id = character(), paragraph = integer(), line = integer(), column = integer(), kind = character(),
             rule = character(), choice = character(), alternative = character(), ambiguous = logical(),
             evidence = character(), context = character(), stringsAsFactors = FALSE)
}

# Choices that a user may impose on each kind of decision. Some rules are narrower: a blank-line separator and
# the closing of a paragraph must split, and an orphan hyphen has no continuation to join. A structure record
# only flags possible non-prose, so it has nothing to choose.
.override.choices <- list(paragraph = c("split", "keep"), hyphen = c("drop", "retain", "space"),
                          join = c("retain", "space"), layout = c("split", "keep"), sentence = c("split", "keep"),
                          structure = "reflow")
.override.rule.choices <- list(P_BLANK = "split", S_PARAGRAPH_END = "split", H_ORPHAN = "keep")

# Check the shape of user overrides before any decision is made. Unknown IDs are reported only after the run,
# because an ID can name any decision recorded by the passes.
.checkOverrides <- function(overrides) {
  if (is.null(overrides) || !length(overrides)) return(character())
  if (!is.character(overrides) || anyNA(overrides) || is.null(names(overrides)) ||
      anyNA(names(overrides)) || any(!nzchar(names(overrides)))) {
    stop("overrides must be a named character vector of choices, named by audit ID.", call. = FALSE)
  }
  if (anyDuplicated(names(overrides))) {
    stop("Duplicated override IDs: ", paste(unique(names(overrides)[duplicated(names(overrides))]), collapse = ", "),
         call. = FALSE)
  }
  # An audit ID has the form line:column:kind. The regex requires two runs of digits, each followed by a colon,
  # and then a lowercase kind name such as `sentence`; anything else cannot match an audit row.
  ids <- names(overrides)
  malformed <- !grepl("^[0-9]+:[0-9]+:[a-z]+$", ids)
  if (any(malformed)) stop("Malformed override IDs: ", paste(ids[malformed], collapse = ", "), call. = FALSE)

  # Compare each choice with those allowed for the kind named at the end of its ID.
  kinds <- sub("^.*:", "", ids)
  unknown.kind <- !kinds %in% names(.override.choices)
  if (any(unknown.kind)) stop("Unknown decision kind in overrides: ", paste(ids[unknown.kind], collapse = ", "),
                              call. = FALSE)
  allowed <- mapply(function(kind, choice) choice %in% .override.choices[[kind]], kinds, overrides)
  if (!all(allowed)) {
    bad <- which(!allowed)
    stop("Invalid override choices: ", paste0(ids[bad], " = ", overrides[bad], " (allowed: ",
         vapply(kinds[bad], function(k) paste(.override.choices[[k]], collapse = "/"), character(1)), ")",
         collapse = "; "), call. = FALSE)
  }
  overrides
}

# Collect decisions from all stages. Source coordinates identify the same decision across runs.
.newReflowAudit <- function(overrides = character()) {
  rows <- list()
  used <- character()

  # Return the user's choice for a decision, or the rule's own choice when no override names it.
  # A rule-specific restriction is checked here because the rule is known only when the decision is made.
  resolve <- function(line, column, kind, rule, choice) {
    id <- paste(line, column, kind, sep = ":")
    if (!id %in% names(overrides)) return(choice)
    wanted <- unname(overrides[[id]])
    narrow <- .override.rule.choices[[rule]]
    if (!is.null(narrow) && !wanted %in% narrow) {
      stop("Override ", id, " = ", wanted, " is not allowed for rule ", rule, " (allowed: ",
           paste(narrow, collapse = "/"), ").", call. = FALSE)
    }
    used <<- union(used, id)
    wanted
  }

  # The caller supplies the original position and the paragraph produced by grouping. Inferred choices
  # stay in the log even if the caller eventually displays only ambiguous decisions. The final choice,
  # possibly imposed by an override, is returned so that the caller applies the decision it recorded.
  record <- function(line, column, kind, rule, choice, alternative, ambiguous, evidence, context, paragraph.number) {
    final <- resolve(line, column, kind, rule, choice)
    id <- paste(line, column, kind, sep = ":")
    if (id %in% names(overrides)) {
      # Keep the original rule and choice in the evidence. A changed choice lists the remaining options.
      evidence <- paste0("Override of ", rule, ": ", choice, " -> ", final, "; ", evidence)
      if (final != choice) alternative <- paste(setdiff(.override.choices[[kind]], final), collapse = " | ")
      rule <- "OVERRIDE"
    }
    rows[[length(rows) + 1L]] <<- data.frame(
      id = id, paragraph = paragraph.number, line = as.integer(line),
      column = as.integer(column), kind = kind, rule = rule, choice = final, alternative = alternative,
      ambiguous = ambiguous, evidence = evidence, context = context, stringsAsFactors = FALSE)
    invisible(final)
  }
  collect <- function() {
    # Every override must have named a decision made in this run. Otherwise it is a typo or refers to an
    # earlier version of the input or of the rules.
    unused <- setdiff(names(overrides), used)
    if (length(unused)) {
      stop("Unknown or obsolete override IDs: ", paste(unused, collapse = ", "),
           ". Inspect a fresh audit of the original input.", call. = FALSE)
    }
    # Decisions arrive in stage order. Present them in reading order, with the kind breaking ties at a position.
    log <- if (length(rows)) do.call(rbind, rows) else .emptyReflowAudit()
    log <- log[order(log$line, log$column, log$kind), , drop = FALSE]
    rownames(log) <- NULL
    log
  }
  list(record = record, resolve = resolve, collect = collect)
}

#' Extract the audit table from a reflow result
#'
#' Works with both forms returned by [reflow()]: the list from `details = TRUE` and the character vector
#' from `details = FALSE`, which carries its audit as an attribute.
#'
#' @param x A result of [reflow()].
#' @return The audit data frame described in [reflow()].
#' @examples
#' r <- reflow(c("I met Prof. John C.", "Nash. He was driving a Ford model T.", "That was unexpected."))
#' audit(r)
#' audit(reflow("A short text. It ends here.", details = FALSE))
#' @export
audit <- function(x) {
  # A detailed result stores the table as a component; a plain result stores it as an attribute.
  log <- if (is.list(x) && !is.null(x$audit)) x$audit else attr(x, "audit", exact = TRUE)
  if (!is.data.frame(log)) stop("x does not contain a reflow audit.")
  log
}
