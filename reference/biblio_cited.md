# The most cited papers

The papers ordered by citations, with citations per year and citations
normalised by the mean of the paper's year: the table
\`bibliometrix::biblioAnalysis()\` returns as \`\$MostCitedPapers\`.

## Usage

``` r
biblio_cited(
  data,
  n = 20,
  current_year = as.numeric(format(Sys.Date(), "%Y")),
  span = NULL,
  every = NULL
)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- n:

  How many papers. Default 20; \`Inf\` for all.

- current_year:

  The year citations per year are counted to. Default: this year, as
  bibliometrix does.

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

A \`saqr_biblio\` data frame, one row per paper: \`paper\` (\`SR\`),
\`doi\`, \`citations\`, \`citations_per_year\` (\`citations /
(current_year - PY + 1)\`) and \`normalized_citations\` (\`citations\`
over the mean citations of the papers of the same year).

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\` or \`n\`, or when
\`SR\`, \`TC\` or \`PY\` is absent.

## See also

\[biblio_top()\], \[biblio_describe()\]

## Examples

``` r
papers <- data.frame(
  SR = c("KIM J, 2020, J A", "LEE A, 2020, J A", "CHO M, 2021, J B"),
  DI = c("10.1/a", NA, "10.1/c"),
  TC = c(30, 10, 4),
  PY = c(2020, 2020, 2021)
)
biblio_cited(papers, current_year = 2026)
#> Most cited papers: 3 of 3
#>             paper    doi citations citations_per_year normalized_citations
#>  KIM J, 2020, J A 10.1/a        30             4.2857                  1.5
#>  LEE A, 2020, J A   <NA>        10             1.4286                  0.5
#>  CHO M, 2021, J B 10.1/c         4             0.6667                  1.0
```
