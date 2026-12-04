# Run manually from the package root:
# Rscript data-raw/build-data.R
#
# Preparation-only dependency: jsonlite. Nothing is installed automatically.
# Keep the original physical lines, including blank lines and source notices.
# Raw downloads stay in data-raw/downloads/; compressed datasets go into data/.

if (!file.exists("DESCRIPTION") || read.dcf("DESCRIPTION", fields = "Package")[1L] != "unhardwrapper") {
  stop("Run this script from the unhardwrapper package root.")
}
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("Install 'jsonlite' before running this data preparation script.")
}

dir.create("data-raw/downloads", recursive = TRUE, showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)

# Jane Austen, Pride and Prejudice (Project Gutenberg ebook 1342).
prose_url <- "https://www.gutenberg.org/cache/epub/1342/pg1342.txt"
prose_file <- "data-raw/downloads/prose.txt"
status <- utils::download.file(prose_url, prose_file, mode = "wb")
if (status != 0L) stop("The prose download failed.")
prose <- readLines(prose_file, warn = FALSE, encoding = "UTF-8")
if (!length(prose) || any(grepl("<!DOCTYPE|<html|<\\?xml", utils::head(prose, 5L),
                              ignore.case = TRUE))) {
  stop("The prose response is empty or contains HTML/XML instead of plain text.")
}

# P. Resnick, RFC 5322: Internet Message Format (October 2008).
technical_url <- "https://www.rfc-editor.org/rfc/rfc5322.txt"
technical_file <- "data-raw/downloads/technical.txt"
status <- utils::download.file(technical_url, technical_file, mode = "wb")
if (status != 0L) stop("The technical-text download failed.")
technical <- readLines(technical_file, warn = FALSE, encoding = "UTF-8")
if (!length(technical) || any(grepl("<!DOCTYPE|<html|<\\?xml", utils::head(technical, 5L),
                                  ignore.case = TRUE))) {
  stop("The technical response is empty or contains HTML/XML instead of plain text.")
}

# Topeka newspaper OCR, 10 December 1919 (Library of Congress).
ocr_url <- paste0(
  "https://tile.loc.gov/text-services/word-coordinates-service?segment=",
  "/service/ndnp/khi/batch_khi_bender_ver01/data/sn82016014/00212474198/",
  "1919121001/0753.xml&format=alto_xml&full_text=1"
)
ocr_file <- "data-raw/downloads/newspaper-ocr.json"
status <- utils::download.file(ocr_url, ocr_file, mode = "wb")
if (status != 0L) stop("The newspaper OCR download failed.")

# The response can nest full_text under a source-path key. Inspect those fields
# only, then keep the longest nonempty text rather than a metadata snippet.
ocr_nodes <- list(jsonlite::fromJSON(ocr_file, simplifyVector = FALSE))
ocr_text <- character()
while (length(ocr_nodes)) {
  node <- ocr_nodes[[length(ocr_nodes)]]
  ocr_nodes[[length(ocr_nodes)]] <- NULL
  if (!is.list(node)) next
  if ("full_text" %in% names(node)) {
    ocr_text <- c(ocr_text, as.character(unlist(node[["full_text"]], use.names = FALSE)))
    node[["full_text"]] <- NULL
  }
  ocr_nodes <- c(ocr_nodes, node[vapply(node, is.list, logical(1))])
}
ocr_text <- unique(ocr_text[!is.na(ocr_text) & nzchar(ocr_text)])
if (!length(ocr_text)) stop("The OCR response contains no nonempty full_text field.")
ocr_text <- ocr_text[which.max(nchar(ocr_text))]
if (nchar(ocr_text) < 100L) stop("The OCR response is unexpectedly short.")

ocr_text_file <- "data-raw/downloads/newspaper-ocr.txt"
writeLines(enc2utf8(ocr_text), ocr_text_file, sep = "", useBytes = TRUE)
newspaper_ocr <- readLines(ocr_text_file, warn = FALSE, encoding = "UTF-8")

# Save only after all three sources have been obtained successfully.
save(prose, file = "data/prose.rda", compress = "xz")
save(technical, file = "data/technical.rda", compress = "xz")
save(newspaper_ocr, file = "data/newspaper_ocr.rda", compress = "xz")
message("Saved prose, technical and newspaper_ocr in data/ (xz compression).")
