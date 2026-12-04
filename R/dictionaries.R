# Load the selected raw dictionary pair and cache word checks for one reflow call.
.loadDictionary <- function(lang, optional = FALSE) {
  if (!requireNamespace("hunspell", quietly = TRUE)) {
    if (optional) return(NULL)
    stop("Package 'hunspell' is required to repair wrapped hyphens.")
  }
  # When sourcing from the project, find the files under inst. An installed package has them at its root.
  directory <- file.path("inst", "dictionaries")
  if (!all(file.exists(file.path(directory, paste0(lang, c(".dic", ".aff")))))) {
    directory <- system.file("dictionaries", package = "reflower")
  }
  files <- file.path(directory, paste0(lang, c(".dic", ".aff")))
  if (!nzchar(directory) || !all(file.exists(files))) {
    if (optional) return(NULL)
    stop("Dictionary files for ", lang, " are missing. Run data-raw/build-dictionaries.R from the package root.")
  }
  # The affix file tells Hunspell how to interpret the stems and flags in the dictionary file.
  dictionary <- hunspell::dictionary(files[1L], affix = files[2L])
  cache <- new.env(parent = emptyenv())
  function(words) {
    words <- as.character(words)
    # Check each new spelling once, accepting either the original or its lowercase form. Keep the results
    # for the rest of the call and return them in the same order as the requested words.
    new.words <- unique(words[!vapply(words, exists, logical(1), envir = cache, inherits = FALSE)])
    if (length(new.words)) {
      accepted <- hunspell::hunspell_check(c(new.words, tolower(new.words)), dict = dictionary)
      accepted <- accepted[seq_along(new.words)] | accepted[length(new.words) + seq_along(new.words)]
      for (i in seq_along(new.words)) assign(new.words[i], accepted[i], envir = cache)
    }
    vapply(words, get, logical(1), envir = cache, inherits = FALSE, USE.NAMES = FALSE)
  }
}

# One recogniser serves both kinds of word repair across all paragraphs in a call.
.newReflowDictionary <- function(lang, repair.unmarked) {
  dictionary <- NULL
  check.unmarked <- repair.unmarked
  lookup <- function(words, optional = FALSE) {
    if (optional && !check.unmarked) return(NULL)
    # Visible wraps require the dictionary when they need a lexical decision. For an unmarked OCR split,
    # a missing dictionary simply leaves the space between the physical lines.
    if (is.null(dictionary)) {
      dictionary <<- if (optional) .loadDictionary(lang, optional = TRUE) else .loadDictionary(lang)
      # If the optional check cannot load a dictionary, skip further unmarked checks in this call.
      if (optional && is.null(dictionary)) {
        check.unmarked <<- FALSE
        return(NULL)
      }
    }
    dictionary(words)
  }
  list(lookup = lookup, loaded = function() !is.null(dictionary), can.repair.unmarked = function() check.unmarked)
}
