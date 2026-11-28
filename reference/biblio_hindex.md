# h-, g- and m-index of authors or sources

The impact indices of every author or source in the corpus, from the
citations of its papers there: the values of \`bibliometrix::Hindex()\`.

\* \`h_index\`: the largest h with h papers cited at least h times
(Hirsch, 2005); \* \`g_index\`: the largest g whose g most cited papers
have at least g squared citations together, g not above the number of
papers (Egghe, 2006); \* \`m_index\`: \`h_index\` over the years since
the first paper, counted to \`current_year\`.

Papers without a citation count are left out. Author names are read as
bibliometrix reads them here (commas and repeated spaces made one
space). Unlike bibliometrix, an author or source whose papers have no
citations is kept, with an index of 0, and a missing name is not an
entry.

## Usage

``` r
biblio_hindex(
  data,
  what = c("authors", "sources"),
  n = 20,
  sep = ";",
  current_year = as.numeric(format(Sys.Date(), "%Y")),
  span = NULL,
  every = NULL
)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- what:

  \`"authors"\` (default) or \`"sources"\`.

- n:

  How many rows to return, from the top. Default 20; \`Inf\` for all.

- sep:

  The separator inside a field. Default \`";"\`.

- current_year:

  The year the m-index is counted to. Default: this year, as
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

A \`saqr_biblio\` data frame, one row per author or source, highest
\`h_index\` first (then \`g_index\`, citations, name): \`name\`,
\`h_index\`, \`g_index\`, \`m_index\`, \`citations\`, \`papers\` and
\`first_year\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\`, \`n\` or
\`current_year\`, or when \`TC\`, \`PY\` or the name column is absent.

## References

Hirsch, J. E. (2005). An index to quantify an individual's scientific
research output. \*Proceedings of the National Academy of Sciences\*,
102(46), 16569-16572.
[doi:10.1073/pnas.0507655102](https://doi.org/10.1073/pnas.0507655102)

Egghe, L. (2006). Theory and practise of the g-index.
\*Scientometrics\*, 69(1), 131-152.
[doi:10.1007/s11192-006-0144-7](https://doi.org/10.1007/s11192-006-0144-7)

## See also

\[biblio_cited()\], \[biblio_top()\]

## Examples

``` r
papers <- data.frame(
  AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
  SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
  TC = c(10, 3, 5, 0),
  PY = c(2020, 2021, 2021, 2022)
)
biblio_hindex(papers, current_year = 2026)
#> h-index of authors: 4 of 4
#>    name h_index g_index m_index citations papers first_year
#>   KIM J       3       3  0.4286        18      3       2020
#>   LEE A       2       2  0.2857        15      2       2020
#>  PARK S       1       1  0.1667         5      1       2021
#>   CHO M       0       0  0.0000         0      1       2022
biblio_hindex(papers, what = "sources", current_year = 2026)
#> h-index of sources: 2 of 2
#>       name h_index g_index m_index citations papers first_year
#>  JOURNAL A       2       3  0.2857        13      3       2020
#>  JOURNAL B       1       1  0.1667         5      1       2021
```
