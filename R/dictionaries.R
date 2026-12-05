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
  recogniser <- function(words) {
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

  # Recognising two valid parts can be enough for Hunspell to accept a compound. This separate check
  # looks for a listed hyphenated entry or a listed stem that Hunspell derives using the affix rules.
  entries <- NULL
  attr(recogniser, "hyphenated") <- function(words) {
    if (is.null(entries)) {
      # Skip the initial word count. Remove the tab and everything after it to drop morphology fields.
      # The negative look-behind before / excludes a slash preceded by a backslash, so only an unescaped
      # slash starts the affix flags. Unescape slashes and index only stems with a literal hyphen.
      stems <- readLines(files[1L], encoding = "UTF-8", warn = FALSE)[-1L]
      stems <- sub("(?<!\\\\)/.*$", "", sub("\t.*$", "", stems), perl = TRUE)
      stems <- gsub("\\/", "/", stems, fixed = TRUE)
      entries <<- unique(tolower(stems[grepl("-", stems, fixed = TRUE)]))
    }
    words <- as.character(words)
    # Check the word itself and the stems that the affix rules allow, keeping the result case-insensitive.
    found <- hunspell::hunspell_stem(words, dict = dictionary)
    tolower(words) %in% entries | vapply(found, function(stem) any(tolower(stem) %in% entries), logical(1))
  }
  recogniser
}

# One recogniser serves both kinds of word repair across all paragraphs in a call. A user-supplied recogniser
# replaces the bundled Hunspell pair for the whole call.
.newReflowDictionary <- function(lang, repair.unmarked, custom = NULL) {
  dictionary <- if (!is.null(custom)) .customDictionary(custom)
  attempted <- !is.null(custom)
  other <- NULL
  other.attempted <- FALSE
  other.lang <- if (lang == "en_GB") "en_US" else "en_GB"
  warned <- FALSE
  check.unmarked <- repair.unmarked
  lookup <- function(words, optional = FALSE) {
    if (optional && !check.unmarked) return(NULL)
    # Load the bundled dictionary on the first lexical query, and try only once per call.
    if (!attempted) {
      attempted <<- TRUE
      dictionary <<- .loadDictionary(lang, optional = TRUE)
    }
    if (is.null(dictionary)) {
      # For an unmarked OCR split, a missing dictionary simply leaves the space between the physical lines.
      if (optional) {
        check.unmarked <<- FALSE
        return(NULL)
      }
      # A visible wrap still needs a decision. Report unknown verdicts (NA) rather than rejections, so that
      # the hyphen rules fall back to attestation, case and the inconclusive-evidence petals.
      if (!warned) {
        warned <<- TRUE
        warning("No dictionary is available (install 'hunspell' or supply `dictionary`); ",
                "lexical verdicts are unknown (NA).", call. = FALSE)
      }
      return(rep(NA, length(words)))
    }
    dictionary(words)
  }
  # The entry check follows a positive lookup. Only recognisers that supply a hyphenated-entry
  # method can give a verdict here, so the fallback for a custom word list is NA.
  entry <- function(words) {
    finder <- attr(dictionary, "hyphenated")
    if (is.null(finder)) return(rep(NA, length(words)))
    as.logical(finder(words))
  }

  # Open the other bundled dictionary only when the comparison is requested. Save the outcome of the
  # first attempt, even if the files are missing. A custom recogniser has no configured counterpart.
  dialect <- function(words) {
    if (!is.null(custom)) return(NULL)
    if (!other.attempted) {
      other.attempted <<- TRUE
      other <<- .loadDictionary(other.lang, optional = TRUE)
    }
    if (is.null(other)) return(NULL)
    structure(other(words), lang = other.lang)
  }
  list(lookup = lookup, loaded = function() !is.null(dictionary), can.repair.unmarked = function() check.unmarked,
       entry = entry, dialect = dialect)
}

# Wrap a user recogniser with a per-call cache and check that it returns one TRUE, FALSE or NA per word.
.customDictionary <- function(recogniser) {
  cache <- new.env(parent = emptyenv())
  wrapper <- function(words) {
    words <- as.character(words)
    # Ask the recogniser only about spellings that this call has not seen before.
    new.words <- unique(words[!vapply(words, exists, logical(1), envir = cache, inherits = FALSE)])
    if (length(new.words)) {
      verdicts <- recogniser(new.words)
      if (!is.logical(verdicts) || length(verdicts) != length(new.words)) {
        stop("dictionary must return TRUE, FALSE or NA for every queried word.", call. = FALSE)
      }
      for (i in seq_along(new.words)) assign(new.words[i], verdicts[i], envir = cache)
    }
    vapply(words, get, logical(1), envir = cache, inherits = FALSE, USE.NAMES = FALSE)
  }
  # Keep a recogniser's own check for listed hyphenated spellings, as supplied by dictionary().
  attr(wrapper, "hyphenated") <- attr(recogniser, "hyphenated")
  wrapper
}

#' Build a Hunspell word recogniser
#'
#' Combine one or more bundled Hunspell dictionaries with optional extra words. A word is recognised when any of
#' the dictionaries accepts its original or lowercase spelling, or when it appears among `extra`. Pass the result
#' to the `dictionary` argument of [reflow()].
#'
#' @param lang Dictionary languages. `UK`, `GB` and `EN` select British English; `USA` selects American English.
#'   Several values combine the dictionaries.
#' @param extra Character vector of additional words to accept, such as names or technical terms.
#' @return A vectorised function that takes a character vector and returns a logical vector of the same length.
#' @examples
#' if (requireNamespace("hunspell", quietly = TRUE)) {
#'   lexicon <- dictionary(c("UK", "USA"), extra = "spectrofluorometric")
#'   lexicon(c("internationalisation", "internationalization", "spectrofluorometric", "flowerish"))
#' }
#' @export
dictionary <- function(lang = "UK", extra = character()) {
  if (!is.character(lang) || !length(lang) || anyNA(lang) || !all(lang %in% c("UK", "GB", "USA", "EN"))) {
    stop("lang must contain UK, GB, USA or EN.")
  }
  if (!is.character(extra) || anyNA(extra)) stop("extra must be a character vector without NA.")
  if (!requireNamespace("hunspell", quietly = TRUE)) stop("Package 'hunspell' is required to build a dictionary.")

  # Map the language names to the bundled file pairs and load each pair once. Each loader keeps its own cache.
  codes <- unique(ifelse(lang == "USA", "en_US", "en_GB"))
  recognisers <- lapply(codes, .loadDictionary)

  # Extra words are compared in their original and lowercase forms, as the Hunspell checks are.
  extra.words <- unique(c(extra, tolower(extra)))
  lexicon <- function(words) {
    words <- as.character(words)
    known <- words %in% extra.words | tolower(words) %in% extra.words
    for (recognise in recognisers) known <- known | recognise(words)
    known
  }
  # An explicitly supplied extra word counts as a listed spelling. Each configured dictionary
  # can also confirm the entry using its own stems and affix rules.
  attr(lexicon, "hyphenated") <- function(words) {
    words <- as.character(words)
    listed <- tolower(words) %in% tolower(extra)
    for (recognise in recognisers) listed <- listed | attr(recognise, "hyphenated")(words)
    listed
  }
  lexicon
}

#' Build a word recogniser from a fixed word list
#'
#' A deterministic recogniser for tests, examples and specialised vocabularies. It needs no optional packages.
#'
#' @param words Character vector of accepted words.
#' @param ignore.case Compare words without regard to case?
#' @param unknown Verdict for a word that is not in the list: `FALSE` (rejected) or `NA` (unknown).
#' @return A vectorised function that takes a character vector and returns a logical vector of the same length.
#' @examples
#' lexicon <- wordlist(c("international", "isation", "settle"))
#' lexicon(c("International", "nation"))
#' reflow(c("They will set", "tle disputes."), dictionary = wordlist("settle"))$text
#' @export
wordlist <- function(words, ignore.case = TRUE, unknown = FALSE) {
  if (!is.character(words) || anyNA(words)) stop("words must be a character vector without NA.")
  if (!is.logical(ignore.case) || length(ignore.case) != 1L || is.na(ignore.case)) {
    stop("ignore.case must be TRUE or FALSE.")
  }
  if (!identical(unknown, FALSE) && !identical(unknown, NA)) stop("unknown must be FALSE or NA.")
  # Normalise the list once; the recogniser normalises each query the same way.
  key <- if (ignore.case) tolower else identity
  accepted <- unique(key(words))
  function(x) {
    known <- key(as.character(x)) %in% accepted
    known[!known] <- unknown
    known
  }
}
