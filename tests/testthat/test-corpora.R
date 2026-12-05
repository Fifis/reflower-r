test_that("testCorpora summarises each input and writes its sentences and audit", {
  # Avoid words in the default abbreviation lists, such as `line`, which would keep sentences together.
  inputs <- list(alpha = c("One sentence.", "Two sentences."), beta = c("A para.", "", "B para."))
  folder <- tempfile("corpora-")
  result <- testCorpora(inputs, output.dir = folder, repair.unmarked = FALSE)

  expect_identical(names(result), c("source", "lines", "nonblank", "paragraphs", "sentences", "decisions",
                                    "ambiguous", "seconds", "md5"))
  expect_identical(result$source, c("alpha", "beta"))
  expect_identical(result$lines, c(2L, 3L))
  expect_identical(result$nonblank, c(2L, 2L))
  expect_identical(result$paragraphs, c(1L, 2L))
  expect_identical(result$sentences, c(2L, 2L))

  # The files hold the same sentences and audit as a direct call.
  direct <- reflow(inputs$alpha, repair.unmarked = FALSE)
  expect_identical(readLines(file.path(folder, "alpha-sentences.txt"), encoding = "UTF-8"), direct$text)
  audit.file <- utils::read.csv(file.path(folder, "alpha-audit.csv"), fileEncoding = "UTF-8")
  expect_equal(nrow(audit.file), nrow(direct$audit))
  expect_identical(audit.file$id, direct$audit$id)

  # An in-memory input is checksummed as the UTF-8 file that writeLines() writes.
  path <- tempfile(fileext = ".txt")
  writeLines(enc2utf8(inputs$beta), path, useBytes = TRUE)
  expect_identical(result$md5[2L], unname(tools::md5sum(path)))
})

test_that("testCorpora reads file inputs and checksums them as stored", {
  path <- tempfile(fileext = ".txt")
  writeLines(c("A file. It ends."), path)
  result <- testCorpora(c(gamma = path))

  expect_identical(result$md5, unname(tools::md5sum(path)))
  expect_identical(result$sentences, 2L)
})

test_that("testCorpora uses the bundled datasets by default", {
  # Replace reflow with a fast stub: only the loading of the default datasets is under test here.
  stub <- function(x, ...) {
    list(text = character(), audit = .emptyReflowAudit(), input = x, wrap.profile = list(nonblank = sum(nzchar(x))),
         summary = list(paragraphs = 0L, sentences = 0L, decisions = 0L, ambiguous = 0L))
  }
  local_mocked_bindings(reflow = stub, .package = "reflower")
  result <- testCorpora()

  expect_identical(result$source, c("prose", "technical", "newspaper_ocr"))
  expect_identical(result$lines, c(length(prose), length(technical), length(newspaper_ocr)))
})

test_that("testCorpora rejects unnamed, duplicated, missing or malformed inputs", {
  expect_error(testCorpora(list(c("a."))), "inputs must be named")
  expect_error(testCorpora(list(a = "a.", a = "b.")), "inputs must be named")
  expect_error(testCorpora(c(missing = tempfile())), "Missing input files")
  expect_error(testCorpora(list(a = 1:3)), "Each input must be a character vector")
})
