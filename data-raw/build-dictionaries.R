# Run from the package root: Rscript data-raw/build-dictionaries.R
# Download raw Hunspell dictionary/affix pairs and their upstream notices.
# This preparation script is excluded from package builds; inst/dictionaries is installed with the package.

if (!file.exists("DESCRIPTION") || read.dcf("DESCRIPTION", fields = "Package")[1L] != "reflower") {
  stop("Run this script from the reflower package root.")
}

ref <- "master"
base.url <- paste0("https://raw.githubusercontent.com/LibreOffice/dictionaries/", ref, "/en/")
file.names <- c("en_GB.dic", "en_GB.aff", "en_US.dic", "en_US.aff", "README_en_GB.txt", "README_en_US.txt",
                "license.txt", "README.txt",
                # Liang hyphenation patterns for the H_PATTERN petal, with their licence notices.
                "hyph_en_GB.dic", "hyph_en_US.dic", "README_hyph_en_GB.txt", "README_hyph_en_US.txt")
download.directory <- tempfile("reflower-dictionaries-")
dir.create(download.directory)

# Obtain and validate every file before replacing existing dictionary resources.
tryCatch({
  for (file.name in file.names) {
    destination <- file.path(download.directory, file.name)
    status <- utils::download.file(paste0(base.url, file.name), destination, mode = "wb")
    if (status != 0L || !file.exists(destination) || file.info(destination)$size == 0L) {
      stop("Dictionary download failed: ", file.name)
    }
    header <- readLines(destination, n = 5L, warn = FALSE, encoding = "UTF-8")
    # A server may send an HTML page even when the download succeeds. Reject ordinary HTML headers.
    if (any(grepl("<!DOCTYPE|<html", header, ignore.case = TRUE))) {
      stop("Received HTML instead of a dictionary resource: ", file.name)
    }
    # A spelling dictionary starts with its word count. ^[0-9]+$ requires a whole line of digits.
    # A hyphenation file starts with its encoding, so it skips the word-count check.
    if (endsWith(file.name, ".dic") && !startsWith(file.name, "hyph_") &&
        (!length(header) || !grepl("^[0-9]+$", header[1L]))) {
      stop("Invalid dictionary word-count header: ", file.name)
    }
  }
  directory <- file.path("inst", "dictionaries")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  copied <- file.copy(file.path(download.directory, file.names), directory, overwrite = TRUE)
  if (!all(copied)) stop("Could not save every dictionary resource in inst/dictionaries.")
}, finally = unlink(download.directory, recursive = TRUE))

message("Saved British and American English dictionaries, hyphenation patterns and notices in inst/dictionaries/.")
