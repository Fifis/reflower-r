# unhardwrapper

`unhardwrapper` turns hard-wrapped English prose into one sentence per line,
with one empty line between paragraphs. It records ambiguous decisions in an
audit table, so the user can review hyphen repairs and sentence boundaries and re-run
with explicit corrections. Set `mark = TRUE` to place searchable text markers
(`!TODO!` by default) at ambiguous boundaries for manual review.


## Installation

Install the development version from the GitHub repository:

```r
install.packages("remotes")
remotes::install_github("Fifis/reflower")
library(reflower)

