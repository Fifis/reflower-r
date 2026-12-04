# Load the selected raw dictionary pair and cache word checks for one reflow call.
.loadDictionary <- function(lang, optional = FALSE) {
  if (!requireNamespace("hunspell", quietly = TRUE)) {
    if (optional) return(NULL)
    stop("Package 'hunspell' is required to repair wrapped hyphens.")
  }
  directory <- file.path("inst", "dictionaries")
  if (!all(file.exists(file.path(directory, paste0(lang, c(".dic", ".aff")))))) {
    directory <- system.file("dictionaries", package = "reflower")
  }
  files <- file.path(directory, paste0(lang, c(".dic", ".aff")))
  if (!nzchar(directory) || !all(file.exists(files))) {
    if (optional) return(NULL)
    stop("Dictionary files for ", lang, " are missing. Run data-raw/build-dictionaries.R from the package root.")
  }
  dictionary <- hunspell::dictionary(files[1L], affix = files[2L])
  cache <- new.env(parent = emptyenv())
  function(words) {
    words <- as.character(words)
    new.words <- unique(words[!vapply(words, exists, logical(1), envir = cache, inherits = FALSE)])
    if (length(new.words)) {
      accepted <- hunspell::hunspell_check(c(new.words, tolower(new.words)), dict = dictionary)
      accepted <- accepted[seq_along(new.words)] | accepted[length(new.words) + seq_along(new.words)]
      for (i in seq_along(new.words)) assign(new.words[i], accepted[i], envir = cache)
    }
    vapply(words, get, logical(1), envir = cache, inherits = FALSE, USE.NAMES = FALSE)
  }
}
