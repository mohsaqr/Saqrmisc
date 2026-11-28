# Papers per year, in all or for the most frequent entries

\`what = "documents"\` gives the annual production, as bibliometrix's
\`summary()\` reports it. Any other \`what\` gives, for its \`n\` most
frequent entries (as \[biblio_top()\] ranks them), their appearances in
each year and the share of that year's papers.

## Usage

``` r
biblio_trend(
  data,
  what = c("documents", "sources", "authors", "institutions", "countries", "keywords",
    "keywords_plus", "document_types"),
  n = 10,
  year = "PY",
  column = NULL,
  sep = ";",
  span = NULL
)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- what:

  \`"documents"\` (default) or a field of \[biblio_top()\].

- n:

  How many entries to follow. Default 10. Not used for \`"documents"\`.

- year:

  The publication-year column. Default \`"PY"\`.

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

## Value

A \`saqr_biblio\` data frame, one row per year and entry, every year
from the first to the last for each entry: \`year\`, \`name\`
(\`"documents"\` for the annual production), \`papers\`, \`percent\` (of
all papers with a year for \`"documents"\`, of that year's papers
otherwise), \`rank\` (the entry's place among the followed entries in
that year, \`NA\` without papers) and \`citations_per_paper\` (mean
citations of those papers; \`NA\` without \`TC\`).

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\`, column, \`n\` or
\`year\` column. A message counts the papers without a year, which are
left out.

## See also

\[biblio_top()\], \[biblio_describe()\]

## Examples

``` r
papers <- data.frame(
  SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
  PY = c(2020, 2020, 2021, 2022)
)
biblio_trend(papers)
#> Annual production: 4 papers, 2020 to 2022
#>  year      name papers percent rank citations_per_paper
#>  2020 documents      2      50    1                  NA
#>  2021 documents      1      25    1                  NA
#>  2022 documents      1      25    1                  NA
biblio_trend(papers, what = "sources", n = 2)
#> The 2 most frequent sources by year, 2020 to 2022
#>  year      name papers percent rank citations_per_paper
#>  2020 JOURNAL A      2     100    1                  NA
#>  2021 JOURNAL A      0       0   NA                  NA
#>  2022 JOURNAL A      1     100    1                  NA
#>  2020 JOURNAL B      0       0   NA                  NA
#>  2021 JOURNAL B      1     100    1                  NA
#>  2022 JOURNAL B      0       0   NA                  NA
```
