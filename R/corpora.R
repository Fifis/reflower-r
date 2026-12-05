#' Reflow whole corpora and summarise the results
#'
#' Run [reflow()] over each input, optionally write the sentences and the audit to files, and return descriptive
#' statistics with an MD5 checksum of each input. These are smoke tests of how the rules behave on real documents,
#' not accuracy measurements.
#'
#' @param inputs A named list of character vectors of physical lines, or a named character vector of paths to UTF-8
#'   text files. `NULL` uses the bundled datasets [prose], [technical] and [newspaper_ocr].
#' @param output.dir Directory for `<name>-sentences.txt` and `<name>-audit.csv`, created if necessary. `NULL` writes
#'   no files.
#' @param ... Further arguments for [reflow()], such as `dictionary` or `paragraphs`.
#' @return A data frame with one row per input: `source`, physical `lines`, `nonblank` lines, `paragraphs`, output
#'   `sentences`, audit `decisions`, `ambiguous` decisions, elapsed `seconds`, and the `md5` checksum. A file input is
#'   checksummed as stored; a character vector is checksummed as the UTF-8 file that `writeLines()` would write.
#' @examples
#' testCorpora(list(sample = prose[100:130]))
#' \dontrun{
#' testCorpora(output.dir = "results")
#' }
#' @export
testCorpora <- function(inputs = NULL, output.dir = NULL, ...) {
  # Use the bundled datasets by default. They are lazy data, so load them into a private environment.
  if (is.null(inputs)) {
    datasets <- new.env()
    utils::data(list = c("prose", "technical", "newspaper_ocr"), package = "reflower", envir = datasets)
    inputs <- mget(c("prose", "technical", "newspaper_ocr"), envir = datasets)
  }
  if (!length(inputs) || is.null(names(inputs)) || any(!nzchar(names(inputs))) || anyDuplicated(names(inputs))) {
    stop("inputs must be named, with unique non-empty names.")
  }
  # A character vector of inputs names files; a list holds the lines themselves.
  files <- is.character(inputs)
  if (files && !all(file.exists(inputs))) {
    stop("Missing input files: ", paste(inputs[!file.exists(inputs)], collapse = ", "))
  }
  if (!files && !all(vapply(inputs, function(v) is.character(v) && !anyNA(v), logical(1)))) {
    stop("Each input must be a character vector without NA.")
  }
  if (!is.null(output.dir)) dir.create(output.dir, recursive = TRUE, showWarnings = FALSE)

  rows <- lapply(names(inputs), function(name) {
    # The checksum identifies the input used for this run. For files it covers the stored bytes. For a vector
    # it covers the UTF-8 text that writeLines() produces, including its line endings.
    if (files) {
      path <- inputs[[name]]
      lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    } else {
      lines <- inputs[[name]]
      path <- tempfile(fileext = ".txt")
      on.exit(unlink(path), add = TRUE)
      writeLines(enc2utf8(lines), path, useBytes = TRUE)
    }
    md5 <- unname(tools::md5sum(path))

    # Request the detailed result because the audit and summary supply the output files and counts.
    started <- proc.time()[["elapsed"]]
    r <- reflow(lines, ..., details = TRUE)
    seconds <- proc.time()[["elapsed"]] - started

    # Use the same input name for both files so audit IDs can be traced back to the source.
    if (!is.null(output.dir)) {
      writeLines(enc2utf8(r$text), file.path(output.dir, paste0(name, "-sentences.txt")), useBytes = TRUE)
      utils::write.csv(r$audit, file.path(output.dir, paste0(name, "-audit.csv")), row.names = FALSE,
                       fileEncoding = "UTF-8")
    }
    data.frame(source = name, lines = length(r$input), nonblank = r$wrap.profile$nonblank,
               paragraphs = r$summary$paragraphs, sentences = r$summary$sentences, decisions = r$summary$decisions,
               ambiguous = r$summary$ambiguous, seconds = seconds, md5 = md5, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
