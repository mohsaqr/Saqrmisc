# The most frequent sources, authors, institutions, countries or keywords

Counts one field of a bibliometrix data frame and returns the ranked
table, with each entry's share. The counts are those of
\`bibliometrix::biblioAnalysis()\` (\`\$Sources\`, \`\$Authors\`,
\`\$AuthorsFrac\`, \`\$Affiliations\`, \`\$Countries\`, \`\$DE\`,
\`\$ID\`, \`\$Documents\`), read the same way:

\* an entry is counted once per appearance; \* author and institution
names are trimmed, commas are deleted from source titles, and in
keywords and countries white space, full stops and commas become one
space; \* keywords and countries are counted over papers with distinct
\`SR\` (bibliometrix drops repeated records there); a data frame without
\`SR\` is counted as it is; \* a paper with an empty \`AU_UN\` counts
under the institution \`"NA"\`; \* ties keep the order of \`sort()\`.

## Usage

``` r
biblio_top(
  data,
  what = c("sources", "authors", "institutions", "countries", "keywords",
    "keywords_plus", "document_types"),
  n = 20,
  column = NULL,
  sep = ";",
  span = NULL,
  every = NULL
)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- what:

  \`"sources"\` (\`SO\`, default), \`"authors"\` (\`AU\`),
  \`"institutions"\` (\`AU_UN\`), \`"countries"\` (\`AU1_CO\`, the
  corresponding author's country), \`"keywords"\` (\`DE\`),
  \`"keywords_plus"\` (\`ID\`) or \`"document_types"\` (\`DT\`).

- n:

  How many rows to return, from the top. Default 20; \`Inf\` for all.

- column:

  Another column to count instead, read as bibliometrix's \`tableTag()\`
  reads a field. Default \`NULL\`.

- sep:

  The separator inside a field. Default \`";"\`.

- span:

  The years to describe: the first and the last, such as \`c(1980,
  2025)\`, both included; \`NA\` leaves an end open, as in \`c(2000,
  NA)\`. Papers outside it, and papers without a year, are left out
  before anything is counted, so the result is that of the same call on
  those papers alone. Default \`NULL\`: every paper.

- every:

  Describe each period of this many years on its own: \`10\` for decades
  (\`1980-1989\`, \`1990-1999\` ...), \`5\`, or \`1\` for single years.
  The result is the same table for each period, stacked under a first
  column \`period\`; papers without a year are left out. Default
  \`NULL\`: all years together.

## Value

A \`saqr_biblio\` data frame, one row per entry: \`rank\` (ties share
the lowest rank), \`name\`, \`papers\` (appearances), \`percent_papers\`
(of all papers in \`data\`), \`percent_total\` (of all appearances) and
\`cumulative_percent\` (of all appearances, down the table). For
authors, also \`papers_fractional\` (each paper shared equally among its
authors).

## Errors

Raises \`saqrmisc_bad_input\` when \`data\` is not a data frame with
rows, the column is absent, or \`n\` is not a whole number of 1 or more.

## References

Aria, M., & Cuccurullo, C. (2017). bibliometrix: An R-tool for
comprehensive science mapping analysis. \*Journal of Informetrics\*,
11(4), 959-975.
[doi:10.1016/j.joi.2017.08.007](https://doi.org/10.1016/j.joi.2017.08.007)

## See also

\[biblio_describe()\], \[biblio_threshold()\], \[biblio_dominance()\],
\[biblio_trend()\]

## Examples

``` r
papers <- data.frame(
  AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
  SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
  DE = c("CHATBOT; LEARNING", "CHATBOT", NA, "LEARNING; TUTORING")
)
biblio_top(papers)
#> Top sources: 2 of 2, 4 appearances in 4 papers
#>  rank      name papers percent_papers percent_total cumulative_percent
#>     1 JOURNAL A      3             75            75                 75
#>     2 JOURNAL B      1             25            25                100
biblio_top(papers, what = "authors")
#> Top authors: 4 of 4, 7 appearances in 4 papers
#>  rank   name papers percent_papers percent_total cumulative_percent
#>     1  KIM J      3             75         42.86              42.86
#>     2  LEE A      2             50         28.57              71.43
#>     3  CHO M      1             25         14.29              85.71
#>     3 PARK S      1             25         14.29             100.00
#>  papers_fractional
#>             1.8333
#>             0.8333
#>             1.0000
#>             0.3333
biblio_top(papers, what = "keywords", n = 2)
#> Top keywords: 2 of 3, 5 appearances in 4 papers
#>  rank     name papers percent_papers percent_total cumulative_percent
#>     1  CHATBOT      2             50            40                 40
#>     1 LEARNING      2             50            40                 80
```
