# How the papers are spread: papers per author, per source, citations per paper

The frequency distribution behind a count: how many authors have 1, 2, 3
... papers, how many sources, or how many papers have 0, 1, 2 ...
citations, with a second table of its summary statistics. Fields are
counted as \[biblio_top()\] counts them.

## Usage

``` r
biblio_distribution(
  data,
  what = c("authors", "sources", "institutions", "countries", "keywords",
    "keywords_plus", "citations"),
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

  \`"citations"\` (\`TC\`, citations per paper) or a field of
  \[biblio_top()\] (papers per entry). Default \`"authors"\`.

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

A \`saqr_biblio\` data frame, one row per value: \`value\` (papers per
entry, or citations per paper), \`count\` (entries, or papers, with that
value), \`percent\` and \`cumulative_percent\`. A second table,
\`as.data.frame(x, what = "summary")\`, has one row per statistic
(\`measure\`, \`value\`): \`n\`, \`mean\`, \`sd\`, \`median\`, \`q25\`,
\`q75\`, \`p90\`, \`p99\` and \`max\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\` or a missing column.
Papers without a citation count are left out of \`"citations"\`, with a
message.

## See also

\[biblio_top()\], \[biblio_lotka()\], \[biblio_dominance()\]

## Examples

``` r
papers <- data.frame(
  AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
  TC = c(10, 0, 5, 0)
)
spread <- biblio_distribution(papers)
spread
#> Papers per entry of authors: 4 entries, mean 1.75, median 1.5, maximum 3
#>  value count percent cumulative_percent
#>      1     2      50                 50
#>      2     1      25                 75
#>      3     1      25                100
#> 
#> summary (as.data.frame(x, what = "summary")):
#>  measure    value
#>        n        4
#>     mean     1.75
#>       sd 0.957427
#>   median      1.5
#>      q25        1
#>      q75     2.25
#>      p90      2.7
#>      p99     2.97
#>      max        3
as.data.frame(spread, what = "summary")
#>   measure     value
#> 1       n 4.0000000
#> 2    mean 1.7500000
#> 3      sd 0.9574271
#> 4  median 1.5000000
#> 5     q25 1.0000000
#> 6     q75 2.2500000
#> 7     p90 2.7000000
#> 8     p99 2.9700000
#> 9     max 3.0000000
biblio_distribution(papers, what = "citations")
#> Citations per paper: 4 papers, mean 3.75, median 2.5, maximum 10
#>  value count percent cumulative_percent
#>      0     2      50                 50
#>      5     1      25                 75
#>     10     1      25                100
#> 
#> summary (as.data.frame(x, what = "summary")):
#>  measure   value
#>        n       4
#>     mean    3.75
#>       sd 4.78714
#>   median     2.5
#>      q25       0
#>      q75    6.25
#>      p90     8.5
#>      p99    9.85
#>      max      10
```
