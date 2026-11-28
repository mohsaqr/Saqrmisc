# Corresponding authors' countries, with single- and multiple-country papers

The countries of the corresponding authors, each with its single-country
(\`scp\`) and multiple-country (\`mcp\`) papers and its citations: the
tables bibliometrix's \`summary()\` returns as \`\$MostProdCountries\`
and \`\$TCperCountries\`, in one.

The two columns are split on \`;\`, as bibliometrix splits them.

## Usage

``` r
biblio_countries(data, n = 20, span = NULL, every = NULL)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- n:

  How many countries. Default 20; \`Inf\` for all.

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

A \`saqr_biblio\` data frame, one row per country, most papers first:
\`rank\`, \`country\`, \`papers\`, \`share\` (of the papers with a
country, a proportion as bibliometrix reports it), \`percent\`, \`scp\`,
\`mcp\`, \`mcp_ratio\`, and, when \`data\` has \`TC\`, \`citations\` and
\`citations_per_paper\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\` or \`n\`, or when
\`AU1_CO\` or \`AU_CO\` is absent (\`bibliometrix::metaTagExtraction()\`
adds them).

## See also

\[biblio_top()\], \[biblio_describe()\]

## Examples

``` r
papers <- data.frame(
  AU1_CO = c("FINLAND", "FINLAND", "SPAIN", "FINLAND"),
  AU_CO = c("FINLAND", "FINLAND;SPAIN", "SPAIN", "FINLAND;FINLAND"),
  TC = c(10, 4, 2, 0)
)
biblio_countries(papers)
#> Corresponding authors' countries: 2 of 2
#>  rank country papers share percent scp mcp mcp_ratio citations
#>     1 FINLAND      3  0.75      75   2   1    0.3333        14
#>     2   SPAIN      1  0.25      25   1   0    0.0000         2
#>  citations_per_paper
#>                4.667
#>                2.000
```
