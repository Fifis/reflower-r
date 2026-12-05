# English Golden Rules for sentence segmentation, from Pragmatic Segmenter by Kevin S. Dias:
# https://github.com/diasks2/pragmatic_segmenter (README, section "Golden Rules (English)").
#
# The MIT License (MIT)
#
# Copyright (c) 2015 Kevin S. Dias
#
# Permission is hereby granted, free of charge, to any person obtaining
# a copy of this software and associated documentation files (the
# "Software"), to deal in the Software without restriction, including
# without limitation the rights to use, copy, modify, merge, publish,
# distribute, sublicense, and/or sell copies of the Software, and to
# permit persons to whom the Software is furnished to do so, subject to
# the following conditions:
#
# The above copyright notice and this permission notice shall be
# included in all copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
# EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
# MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
# NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE
# LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION
# OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION
# WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
#
# Each rule holds its number, title, input and expected sentences. A `\n` in an input is a physical line break.
# Non-ASCII characters are written as Unicode escapes. Rule 40 is adapted: Pragmatic Segmenter keeps the errant
# newline unless told that the text comes from a PDF, whereas reflow() always joins wrapped lines.

goldenRule <- function(id, title, input, expected, note = "") {
  list(id = id, title = title, input = input, expected = expected, note = note)
}

golden.rules <- list(
  goldenRule(1, "Simple period to end sentence", "Hello World. My name is Jonas.",
             c("Hello World.", "My name is Jonas.")),
  goldenRule(2, "Question mark to end sentence", "What is your name? My name is Jonas.",
             c("What is your name?", "My name is Jonas.")),
  goldenRule(3, "Exclamation point to end sentence", "There it is! I found it.", c("There it is!", "I found it.")),
  goldenRule(4, "One letter upper case abbreviations", "My name is Jonas E. Smith.", "My name is Jonas E. Smith."),
  goldenRule(5, "One letter lower case abbreviations", "Please turn to p. 55.", "Please turn to p. 55."),
  goldenRule(6, "Two letter lower case abbreviations in the middle of a sentence", "Were Jane and co. at the party?",
             "Were Jane and co. at the party?"),
  goldenRule(7, "Two letter upper case abbreviations in the middle of a sentence",
             "They closed the deal with Pitt, Briggs & Co. at noon.",
             "They closed the deal with Pitt, Briggs & Co. at noon."),
  goldenRule(8, "Two letter lower case abbreviations at the end of a sentence",
             "Let's ask Jane and co. They should know.", c("Let's ask Jane and co.", "They should know.")),
  goldenRule(9, "Two letter upper case abbreviations at the end of a sentence",
             "They closed the deal with Pitt, Briggs & Co. It closed yesterday.",
             c("They closed the deal with Pitt, Briggs & Co.", "It closed yesterday.")),
  goldenRule(10, "Two letter (prepositive) abbreviations", "I can see Mt. Fuji from here.",
             "I can see Mt. Fuji from here."),
  goldenRule(11, "Two letter (prepositive & postpositive) abbreviations",
             "St. Michael's Church is on 5th st. near the light.",
             "St. Michael's Church is on 5th st. near the light."),
  goldenRule(12, "Possesive two letter abbreviations", "That is JFK Jr.'s book.", "That is JFK Jr.'s book."),
  goldenRule(13, "Multi-period abbreviations in the middle of a sentence", "I visited the U.S.A. last year.",
             "I visited the U.S.A. last year."),
  goldenRule(14, "Multi-period abbreviations at the end of a sentence", "I live in the E.U. How about you?",
             c("I live in the E.U.", "How about you?")),
  goldenRule(15, "U.S. as sentence boundary", "I live in the U.S. How about you?",
             c("I live in the U.S.", "How about you?")),
  goldenRule(16, "U.S. as non sentence boundary with next word capitalized",
             "I work for the U.S. Government in Virginia.", "I work for the U.S. Government in Virginia."),
  goldenRule(17, "U.S. as non sentence boundary", "I have lived in the U.S. for 20 years.",
             "I have lived in the U.S. for 20 years."),
  goldenRule(18, "A.M. / P.M. as non sentence boundary and sentence boundary",
             paste("At 5 a.m. Mr. Smith went to the bank. He left the bank at 6 P.M. Mr. Smith then went to the",
                   "store."),
             c("At 5 a.m. Mr. Smith went to the bank.", "He left the bank at 6 P.M.",
               "Mr. Smith then went to the store.")),
  goldenRule(19, "Number as non sentence boundary", "She has $100.00 in her bag.", "She has $100.00 in her bag."),
  goldenRule(20, "Number as sentence boundary", "She has $100.00. It is in her bag.",
             c("She has $100.00.", "It is in her bag.")),
  goldenRule(21, "Parenthetical inside sentence",
             "He teaches science (He previously worked for 5 years as an engineer.) at the local University.",
             "He teaches science (He previously worked for 5 years as an engineer.) at the local University."),
  goldenRule(22, "Email addresses", "Her email is Jane.Doe@example.com. I sent her an email.",
             c("Her email is Jane.Doe@example.com.", "I sent her an email.")),
  goldenRule(23, "Web addresses",
             "The site is: https://www.example.50.com/new-site/awesome_content.html. Please check it out.",
             c("The site is: https://www.example.50.com/new-site/awesome_content.html.", "Please check it out.")),
  goldenRule(24, "Single quotations inside sentence", "She turned to him, 'This is great.' she said.",
             "She turned to him, 'This is great.' she said."),
  goldenRule(25, "Double quotations inside sentence", "She turned to him, \"This is great.\" she said.",
             "She turned to him, \"This is great.\" she said."),
  goldenRule(26, "Double quotations at the end of a sentence",
             "She turned to him, \"This is great.\" She held the book out to show him.",
             c("She turned to him, \"This is great.\"", "She held the book out to show him.")),
  goldenRule(27, "Double punctuation (exclamation point)", "Hello!! Long time no see.",
             c("Hello!!", "Long time no see.")),
  goldenRule(28, "Double punctuation (question mark)", "Hello?? Who is there?", c("Hello??", "Who is there?")),
  goldenRule(29, "Double punctuation (exclamation point / question mark)", "Hello!? Is that you?",
             c("Hello!?", "Is that you?")),
  goldenRule(30, "Double punctuation (question mark / exclamation point)", "Hello?! Is that you?",
             c("Hello?!", "Is that you?")),
  goldenRule(31, "List (period followed by parens and no period to end item)", "1.) The first item 2.) The second item",
             c("1.) The first item", "2.) The second item")),
  goldenRule(32, "List (period followed by parens and period to end item)", "1.) The first item. 2.) The second item.",
             c("1.) The first item.", "2.) The second item.")),
  goldenRule(33, "List (parens and no period to end item)", "1) The first item 2) The second item",
             c("1) The first item", "2) The second item")),
  goldenRule(34, "List (parens and period to end item)", "1) The first item. 2) The second item.",
             c("1) The first item.", "2) The second item.")),
  goldenRule(35, "List (period to mark list and no period to end item)", "1. The first item 2. The second item",
             c("1. The first item", "2. The second item")),
  goldenRule(36, "List (period to mark list and period to end item)", "1. The first item. 2. The second item.",
             c("1. The first item.", "2. The second item.")),
  goldenRule(37, "List with bullet", "• 9. The first item • 10. The second item",
             c("• 9. The first item", "• 10. The second item")),
  goldenRule(38, "List with hypthen", "\u{2043}9. The first item \u{2043}10. The second item",
             c("\u{2043}9. The first item", "\u{2043}10. The second item")),
  goldenRule(39, "Alphabetical list", "a. The first item b. The second item c. The third list item",
             c("a. The first item", "b. The second item", "c. The third list item")),
  goldenRule(40, "Errant newline in the middle of a sentence (PDF)",
             "This is a sentence\ncut off in the middle because pdf.",
             "This is a sentence cut off in the middle because pdf.",
             note = "Adapted: the source keeps the newline unless the document type is PDF."),
  goldenRule(41, "Errant newline in the middle of a sentence", "It was a cold \nnight in the city.",
             "It was a cold night in the city."),
  goldenRule(42, "Lower case list separated by newline", "features\ncontact manager\nevents, activities\n",
             c("features", "contact manager", "events, activities")),
  goldenRule(43, "Geo Coordinates", "You can find it at N°. 1026.253.553. That is where the treasure is.",
             c("You can find it at N°. 1026.253.553.", "That is where the treasure is.")),
  goldenRule(44, "Named entities with an exclamation point", "She works at Yahoo! in the accounting department.",
             "She works at Yahoo! in the accounting department."),
  goldenRule(45, "I as a sentence boundary and I as an abbreviation",
             "We make a good team, you and I. Did you see Albert I. Jones yesterday?",
             c("We make a good team, you and I.", "Did you see Albert I. Jones yesterday?")),
  goldenRule(46, "Ellipsis at end of quotation",
             paste0("Thoreau argues that by simplifying one’s life, “the laws of the universe will appear ",
                    "less complex. . . .”"),
             paste0("Thoreau argues that by simplifying one’s life, “the laws of the universe will appear ",
                    "less complex. . . .”")),
  goldenRule(47, "Ellipsis with square brackets",
             "\"Bohr [...] used the analogy of parallel stairways [...]\" (Smith 55).",
             "\"Bohr [...] used the analogy of parallel stairways [...]\" (Smith 55)."),
  goldenRule(48, "Ellipsis as sentence boundary (standard ellipsis rules)",
             paste("If words are left off at the end of a sentence, and that is all that is omitted, indicate the",
                   "omission with ellipsis marks (preceded and followed by a space) and then indicate the end of",
                   "the sentence with a period . . . . Next sentence."),
             c(paste("If words are left off at the end of a sentence, and that is all that is omitted, indicate the",
                     "omission with ellipsis marks (preceded and followed by a space) and then indicate the end of",
                     "the sentence with a period . . . ."), "Next sentence.")),
  goldenRule(49, "Ellipsis as sentence boundary (non-standard ellipsis rules)",
             "I never meant that.... She left the store.", c("I never meant that....", "She left the store.")),
  goldenRule(50, "Ellipsis as non sentence boundary",
             paste("I wasn’t really ... well, what I mean...see . . . what I'm saying, the thing is . . .",
                   "I didn’t mean it."),
             paste("I wasn’t really ... well, what I mean...see . . . what I'm saying, the thing is . . .",
                   "I didn’t mean it.")),
  goldenRule(51, "4-dot ellipsis",
             paste("One further habit which was somewhat weakened . . . was that of combining words into",
                   "self-interpreting compounds. . . . The practice was not abandoned. . . ."),
             c(paste("One further habit which was somewhat weakened . . . was that of combining words into",
                     "self-interpreting compounds."), ". . . The practice was not abandoned. . . .")),
  goldenRule(52, "No whitespace in between sentences",
             "Hello world.Today is Tuesday.Mr. Smith went to the store and bought 1,000.That is a lot.",
             c("Hello world.", "Today is Tuesday.", "Mr. Smith went to the store and bought 1,000.", "That is a lot."))
)
