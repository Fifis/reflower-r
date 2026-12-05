# reflower 0.dev

* Add `overrides` to `reflow()`: a named vector of choices keyed by audit ID replaces the rules' own decisions on a rerun of the original input. Overridden rows carry the rule `OVERRIDE`; unknown or obsolete IDs are an error.
* Add `details = TRUE` to `reflow()`. The detailed list now also holds the reconstructed `paragraphs` and the physical `input`; `details = FALSE` returns the output lines with the audit as an attribute. The new `audit()` extracts the audit from either form.
* Add a pluggable lexicon: `reflow(dictionary = )` accepts any recogniser returning `TRUE`, `FALSE` or `NA`; `dictionary()` combines bundled Hunspell dictionaries with extra words, and `wordlist()` builds a fixed list. Without a dictionary, visible wrap hyphens now get unknown (`NA`) verdicts with a warning instead of an error.
* Add `hardWrap()`, which hard-wraps gold text (ragged or justified, with optional hyphenation, indents and page markers) and records where paragraphs start and words were broken, for evaluating `reflow()`.
* Add `mark = FALSE` and `marker = "!CHECK!"` to `reflower()` for optional inline labels at ambiguous sentence, paragraph, layout, and word boundaries. Markers are to be inserted after analysis, preserving source audit positions.
* Test that variable-width inputs that do not need treatment are not over-treated when it is unnecessary. If there is terminating punctuation `[.!?]` at the end of a line, check (1) internal terminating punctuation and (2) following sentence: maybe it is the `A. U. Thor` or `Prof. Smith` case.
* Make it work in many languages, like [https://github.com/diasks2/pragmatic_segmenter/](Pragmatic Segmenter)

# reflower 0.0.1

* Feature: checking a list of abbreviations (titles, references, connective words and common contractions) to better
  determine when a sentence is or is not ending.
* Feature: reflow hard-wrapped English prose into sentences with a simple rule.
* Feature: created a script for research-corpus downloads and preparation in `data-raw/build-data.R`,  excluded it and the downloads directory from package builds. Note that this script uses `jsonlite` to fetch an OCR’d newspaper from LoC.


## Preamble: how it all started

*(From the creator’s diary.)* I must create an R function, `reflower()`, that would take as input a text file via `readLines()` or a vector of strings that has hard line breaks (fixed or variable maximum column length), analyse it, and rewrap it differently, starting each sentence from a new line and dedicating an entire line to this sentence.

1. Search for similar algorithms online. I bet there are rules and implementations of this technique. We need to borrow from established authoritative sources. I need as many ideas and rules documented (and implemented) as possible.
2. Report all ambiguous cases like ‘I met Prof. John C. Nash. He was driving a Ford model T. That was unexpected.’ I know that ChkTeX has some rules where it warns about the need for `\ ` (forced space) and `\@`. We need to check the source code f ChkTeX to warn about such cases.
3. Handle hyphens carefully. If a line ends with a hyphen, try understanding if this is word-breaking to split a word, or a genuine pre-existing hyphen in the middle of a word. I would download the full English dictionary and check against it if a word without the hyphen exists and the words without the hyphen don't. Then, there will be the case where one split half exists, another doesn't... Like `international- isation`. As for the dictionary, I would download LibreOffice / Hunspell dictionaries with affixes and somehow match against word variants.
4. Test the script on some hard-wrapped text. It must be real. We must find some hard-wrapped documents online: one example of long prose, one of very long technical documentation, and one from some OCR'ed text page that you would deem challenging (maybe a newspaper article). We start by finding online a PDF with prose with text inside, and copy said text. Or maybe we find something particularly challenging with numbers and punctuation, hard-wrap it, and try unwrapping.

We need to document all the principles and rules thoroughly. I want to have a compendium of rules for un-hard-wrapping! Maybe I shall publish this tool as an R package...
Goal for today: write a Markdown file with all the ideas, and principles, and source citations with links, and create an R file with simple functions. It should contain functions to download the LibreOffice / Hunspell dictionaries as well.
For the function, we assume that the paragraphs are separated by a new line (one or more). For the output, use one empty line between the paragraphs. Also consider a mode without empty lines but with first-line indentation.
The unwrapping may be aggressive as long as the programme marks the ambiguous cases, and writing rules for them is the cornerstone of the problem.
As for indentation, the user should be able to choose: the paragraphs are either \n\n-separated or not separated by whitespace at all (one long sheet of text, broken by page, so the only way to identify a paragraph would be indentation (and maybe a capital letter?).

Oh no, now that `fmlogit` is finished, I shall be losing sleep again, this time over un-hard-wrapping...

