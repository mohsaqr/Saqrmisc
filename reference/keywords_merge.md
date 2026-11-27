# Bring a checked keyword sheet back into the data

Applies the sheet that \[keywords_clean()\] wrote with \`level =
"all"\`, after it was checked outside R, and returns the data frame. The
confirmed steps of \[keywords_clean()\] are applied again, then the
sheet, read one of two ways:

\* \`by = "merge"\` (default), for a person or a model that adds a
column \`merge\` and answers \`yes\` or \`no\` in it: \* \`yes\`: the
keyword becomes its \`name\`; \* \`no\`: the keyword keeps its own
spelling, also where cleaning had merged it (a \`confirmed\` row); \*
empty: what cleaning does stands.

\`status\` is not read, so a tool that overwrites it (an LLM run log
writing \`success\` on every row) changes nothing, and rows without a
\`keyword\` or \`name\`, such as a prompt pasted under the table, are
skipped. \* \`by = "edit"\`, for a tool that rewrites the keywords
themselves, such as OpenRefine clustering the \`keyword\` column: every
keyword whose \`keyword\` no longer equals its untouched
\`keyword_backup\` becomes the new text. An edited \`confirmed\` row
moves only that spelling; any other edited keyword moves with all its
spellings. \`merge\` and \`name\` are ignored, and an edit of case or
spacing alone changes nothing.

Rows are matched on \`keyword_backup\` (on \`keyword\` when a sheet has
no backup column with \`by = "merge"\`). Pass the same \`columns\` and
\`replace\` as to \[keywords_clean()\], and the data as it was before
cleaning: a confirmed merge marked \`no\` can only be undone from there
(on cleaned data everything else gives the same result).

## Usage

``` r
keywords_merge(
  data,
  decisions,
  by = c("merge", "edit"),
  columns = "DE",
  replace = NULL,
  output = c("all", "minimal"),
  merge_column = "merge"
)
```

## Arguments

- data:

  A data frame with one row per paper.

- decisions:

  The checked sheet: a data frame (as read with \`rio::import()\` or
  \`readxl::read_excel()\`) or the path of the \`.xlsx\` or \`.csv\`
  file.

- by:

  \`"merge"\` (default) reads the \`merge\` column; \`"edit"\` reads the
  edits of \`keyword\` against \`keyword_backup\`. See above.

- columns, replace, output:

  As in \[keywords_clean()\].

- merge_column:

  With \`by = "merge"\`, the column holding the \`yes\`/\`no\` answers.
  Default \`"merge"\`. Name another when a sheet carries several sets of
  answers, such as \`"merge_KB"\`, or several in order of precedence,
  such as \`c("merge_KB", "merge_LLM")\`: on each row the first column
  with an answer decides, and a later column is read only where the
  earlier ones are empty. Not read with \`by = "edit"\`.

## Value

\`data\`, same class, rows and columns, with the keyword columns
rewritten where they change; with \`output = "all"\`, plus the
\`\_ORIGINAL\` columns. A message reports the counts per column and the
rows applied from the sheet.

## Errors

Raises \`saqrmisc_bad_input\` for a missing sheet; with \`by =
"merge"\`, one without \`name\`, every \`merge_column\` and
\`keyword_backup\` (or \`keyword\`), or answers other than empty,
\`yes\` or \`no\`, or a \`merge_column\` that is not distinct column
names; with \`by = "edit"\`, one without \`keyword\` and
\`keyword_backup\`; and the errors of \[keywords_clean()\].

## See also

\[keywords_clean()\]

## Examples

``` r
papers <- data.frame(
  TI = c("Chatbots in class", "Bots that talk", "Fairness at work", "Unfair bosses"),
  DE = c("CHATBOT; NATURAL LANGUAGE PROCESSING (NLP)", "CHAT-BOTS; NLP",
         "INTERPERSONAL JUSTICE", "INTERPERSONAL INJUSTICE; NLP")
)
sheet <- tempfile(fileext = ".csv")
cleaned <- keywords_clean(papers, level = "all", decisions = sheet, min_papers = 1)
#> file1e5243030348.csv: 3 groups and single keywords, 1 confirmed merges and 2 to check, keywords in 1 or more papers. Nothing is merged yet: add a column `merge` (yes or no), then keywords_merge(data, decisions = "file1e5243030348.csv"). A prompt for a model is in file1e5243030348_prompt.txt.
checked <- utils::read.csv(sheet)
checked$merge <- ifelse(checked$keyword == "NLP", "yes", "no")
utils::write.csv(checked, sheet, row.names = FALSE)
keywords_merge(papers, decisions = sheet)
#> keywords: DE: 6 written forms became 5 keywords; 3 papers changed
#> keywords_merge: from file1e5243030348.csv, 1 keyword(s) marked yes merged into their name, 2 marked no kept apart
#>                  TI                                                   DE
#> 1 Chatbots in class                 CHATBOT; NATURAL LANGUAGE PROCESSING
#> 2    Bots that talk               CHAT-BOTS; NATURAL LANGUAGE PROCESSING
#> 3  Fairness at work                                INTERPERSONAL JUSTICE
#> 4     Unfair bosses INTERPERSONAL INJUSTICE; NATURAL LANGUAGE PROCESSING
#>                                  DE_ORIGINAL
#> 1 CHATBOT; NATURAL LANGUAGE PROCESSING (NLP)
#> 2                             CHAT-BOTS; NLP
#> 3                      INTERPERSONAL JUSTICE
#> 4               INTERPERSONAL INJUSTICE; NLP

# The same sheet edited the way OpenRefine edits it: keyword rewritten,
# keyword_backup untouched.
edited <- utils::read.csv(sheet)
edited$keyword[edited$keyword == "NLP"] <- "NATURAL LANGUAGE PROCESSING"
utils::write.csv(edited, sheet, row.names = FALSE)
keywords_merge(papers, decisions = sheet, by = "edit")
#> keywords: DE: 6 written forms became 4 keywords; 3 papers changed
#> keywords_merge: from file1e5243030348.csv, 1 edited keyword(s) applied, 0 to a spelling not in the data
#>                  TI                                                   DE
#> 1 Chatbots in class                 CHATBOT; NATURAL LANGUAGE PROCESSING
#> 2    Bots that talk                 CHATBOT; NATURAL LANGUAGE PROCESSING
#> 3  Fairness at work                                INTERPERSONAL JUSTICE
#> 4     Unfair bosses INTERPERSONAL INJUSTICE; NATURAL LANGUAGE PROCESSING
#>                                  DE_ORIGINAL
#> 1 CHATBOT; NATURAL LANGUAGE PROCESSING (NLP)
#> 2                             CHAT-BOTS; NLP
#> 3                      INTERPERSONAL JUSTICE
#> 4               INTERPERSONAL INJUSTICE; NLP

# A sheet with the answers of several reviewers: name the column to apply,
# or several, the one that decides first.
reviewed <- transform(checked, merge_KB = merge, merge_LLM = "no", merge = NULL)
keywords_merge(papers, decisions = reviewed, merge_column = "merge_KB")
#> keywords: DE: 6 written forms became 5 keywords; 3 papers changed
#> keywords_merge: from the decisions data frame, 1 keyword(s) marked yes merged into their name, 2 marked no kept apart
#>                  TI                                                   DE
#> 1 Chatbots in class                 CHATBOT; NATURAL LANGUAGE PROCESSING
#> 2    Bots that talk               CHAT-BOTS; NATURAL LANGUAGE PROCESSING
#> 3  Fairness at work                                INTERPERSONAL JUSTICE
#> 4     Unfair bosses INTERPERSONAL INJUSTICE; NATURAL LANGUAGE PROCESSING
#>                                  DE_ORIGINAL
#> 1 CHATBOT; NATURAL LANGUAGE PROCESSING (NLP)
#> 2                             CHAT-BOTS; NLP
#> 3                      INTERPERSONAL JUSTICE
#> 4               INTERPERSONAL INJUSTICE; NLP
keywords_merge(papers, decisions = reviewed, merge_column = c("merge_KB", "merge_LLM"))
#> keywords: DE: 6 written forms became 5 keywords; 3 papers changed
#> keywords_merge: from the decisions data frame, 1 keyword(s) marked yes merged into their name, 2 marked no kept apart
#>                  TI                                                   DE
#> 1 Chatbots in class                 CHATBOT; NATURAL LANGUAGE PROCESSING
#> 2    Bots that talk               CHAT-BOTS; NATURAL LANGUAGE PROCESSING
#> 3  Fairness at work                                INTERPERSONAL JUSTICE
#> 4     Unfair bosses INTERPERSONAL INJUSTICE; NATURAL LANGUAGE PROCESSING
#>                                  DE_ORIGINAL
#> 1 CHATBOT; NATURAL LANGUAGE PROCESSING (NLP)
#> 2                             CHAT-BOTS; NLP
#> 3                      INTERPERSONAL JUSTICE
#> 4               INTERPERSONAL INJUSTICE; NLP
```
