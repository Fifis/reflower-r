# Empty audit table with the same column types as a populated table.
.emptyReflowAudit <- function() {
  data.frame(id = character(), paragraph = integer(), line = integer(), column = integer(), kind = character(),
             rule = character(), choice = character(), alternative = character(), ambiguous = logical(),
             evidence = character(), context = character(), stringsAsFactors = FALSE)
}

# Collect decisions from all stages. Source coordinates identify the same decision across runs.
.newReflowAudit <- function() {
  rows <- list()
  # The caller supplies the original position and the paragraph produced by grouping. Inferred choices
  # stay in the log even if the caller eventually displays only ambiguous decisions.
  record <- function(line, column, kind, rule, choice, alternative, ambiguous, evidence, context, paragraph.number) {
    rows[[length(rows) + 1L]] <<- data.frame(
      id = paste(line, column, kind, sep = ":"), paragraph = paragraph.number, line = as.integer(line),
      column = as.integer(column), kind = kind, rule = rule, choice = choice, alternative = alternative,
      ambiguous = ambiguous, evidence = evidence, context = context, stringsAsFactors = FALSE)
    invisible(NULL)
  }
  collect <- function() {
    # Decisions arrive in stage order. Present them in reading order, with the kind breaking ties at a position.
    log <- if (length(rows)) do.call(rbind, rows) else .emptyReflowAudit()
    log <- log[order(log$line, log$column, log$kind), , drop = FALSE]
    rownames(log) <- NULL
    log
  }
  list(record = record, collect = collect)
}
