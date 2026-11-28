# How concentrated the papers are among sources, authors or keywords

Measures how unevenly the appearances are spread over the entries of one
field, counted as \[biblio_top()\] counts:

\* \`gini\`: the Gini coefficient, 0 when every entry has the same
number of papers, near 1 when a few hold nearly all; \* \`hhi\`: the
Herfindahl-Hirschman index, the sum of squared shares; \*
\`effective_entries\`: \`1 / hhi\`, the number of equal-sized entries
that would be as concentrated; \* \`top\_\<p\>\_percent_share\`: the
percentage of appearances held by the top \`p\` percent of entries (at
least one entry); \* \`entries_for_half\`: the fewest entries that hold
half the appearances, and \`percent_entries_for_half\`, those as a
percentage of all entries.

With \`boot\` above 0, papers are resampled with replacement that many
times and \`hhi\`, \`effective_entries\` and \`entries_for_half\` get a
percentile interval. The other measures count the entries, and a
resample loses the entries with few papers, so its values are biased and
no interval is given for them. A corpus that is the whole population
needs no interval, so the default is none.

## Usage

``` r
biblio_dominance(
  data,
  what = c("sources", "authors", "institutions", "countries", "keywords",
    "keywords_plus", "document_types"),
  top = c(0.01, 0.05, 0.1),
  boot = 0,
  conf_level = 0.95,
  cores = 1,
  seed = NULL,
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

- top:

  The top shares to report, as proportions of entries. Default \`c(0.01,
  0.05, 0.10)\`.

- boot:

  Bootstrap draws for the intervals. Default 0, no intervals.

- conf_level:

  Level of the intervals. Default 0.95.

- cores:

  Processes to run the draws on. Default 1. The result does not depend
  on it. Windows runs on one.

- seed:

  A whole number to make the draws repeatable. Default \`NULL\`.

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

A \`saqr_biblio\` data frame, one row per measure: \`measure\`,
\`value\`, \`conf_low\` and \`conf_high\` (\`NA\` without \`boot\`, and
for the measures that get no interval).

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\`, column, \`top\`,
\`boot\`, \`conf_level\`, \`cores\` or \`seed\`. Warns
\`saqrmisc_serial\` when \`cores\` is above 1 on Windows.

## References

Gini, C. (1912). \*Variabilita e mutabilita\*. Tipografia di Paolo
Cuppini.

Hirschman, A. O. (1964). The paternity of an index. \*The American
Economic Review\*, 54(5), 761-762.

Lorenz, M. O. (1905). Methods of measuring the concentration of wealth.
\*Publications of the American Statistical Association\*, 9(70),
209-219. [doi:10.2307/2276207](https://doi.org/10.2307/2276207)

## See also

\[biblio_top()\], \[biblio_threshold()\], \[biblio_dominance_factor()\]

## Examples

``` r
papers <- data.frame(
  SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A", "JOURNAL C")
)
biblio_dominance(papers)
#> Concentration of sources: 3 entries, 5 appearances
#>                   measure    value conf_low conf_high
#>                   entries        3                   
#>                    papers        5                   
#>                      gini 0.266667                   
#>                       hhi     0.44                   
#>         effective_entries  2.27273                   
#>       top_1_percent_share       60                   
#>       top_5_percent_share       60                   
#>      top_10_percent_share       60                   
#>          entries_for_half        1                   
#>  percent_entries_for_half  33.3333                   
biblio_dominance(papers, boot = 50, seed = 1)
#> Concentration of sources: 3 entries, 5 appearances; 95% intervals from 50 draws
#>                   measure    value conf_low conf_high
#>                   entries        3                   
#>                    papers        5                   
#>                      gini 0.266667                   
#>                       hhi     0.44     0.36         1
#>         effective_entries  2.27273        1   2.77778
#>       top_1_percent_share       60                   
#>       top_5_percent_share       60                   
#>      top_10_percent_share       60                   
#>          entries_for_half        1        1         2
#>  percent_entries_for_half  33.3333                   
```
