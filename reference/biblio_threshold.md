# How many sources, authors or keywords have at least n papers

For each threshold, counts the entries with that many papers or more,
and the share of all entries and of all appearances they hold: how many
journals published 10 papers or more, and what part of the corpus those
journals carry. Counted as \[biblio_top()\] counts.

## Usage

``` r
biblio_threshold(
  data,
  what = c("sources", "authors", "institutions", "countries", "keywords",
    "keywords_plus", "document_types"),
  min_papers = c(1, 2, 5, 10, 20, 50, 100),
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

- min_papers:

  The thresholds: whole numbers of 1 or more. Default \`c(1, 2, 5, 10,
  20, 50, 100)\`.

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

A \`saqr_biblio\` data frame, one row per threshold: \`min_papers\`,
\`entries\` (entries with at least that many papers),
\`percent_entries\` (of all entries), \`papers\` (their appearances) and
\`percent_total\` (of all appearances).

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\`, column or
\`min_papers\`.

## See also

\[biblio_top()\], \[biblio_dominance()\]

## Examples

``` r
papers <- data.frame(
  SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A", "JOURNAL C")
)
biblio_threshold(papers, min_papers = c(1, 2, 3))
#> Sources with at least n papers: 3 entries, 5 appearances
#>  min_papers entries percent_entries papers percent_total
#>           1       3          100.00      5           100
#>           2       1           33.33      3            60
#>           3       1           33.33      3            60
```
