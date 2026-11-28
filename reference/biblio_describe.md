# The main information about a corpus

The figures bibliometrix's \`summary()\` prints as "Main Information
about data", computed the same way, as one tidy table with the
percentages that go with them.

## Usage

``` r
biblio_describe(
  data,
  sep = ";",
  current_year = as.numeric(format(Sys.Date(), "%Y")),
  references = TRUE,
  span = NULL,
  every = NULL
)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- sep:

  The separator inside a field. Default \`";"\`.

- current_year:

  The year ages and citations per year are counted to. Default: this
  year, as bibliometrix does.

- references:

  Count the distinct cited references (\`CR\`)? Default \`TRUE\`. It is
  the slow part on a large corpus; \`FALSE\` gives \`NA\`.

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

A \`saqr_biblio\` data frame, one row per figure: \`measure\`, \`value\`
and \`percent\` (of the papers, where the figure is a number of papers;
else \`NA\`). The measures: \`timespan_start\`, \`timespan_end\`,
\`sources\`, \`documents\`, \`annual_growth_rate\` (bibliometrix's
compound rate, from the first and the last year),
\`average_annual_growth_rate\` (the mean of the year-to-year percentage
changes; not in bibliometrix; see \[biblio_growth()\]),
\`document_average_age\`, \`citations_per_document\`,
\`citations_per_year_per_document\`, \`references\`, one
\`document_type: \<type\>\` per type, \`keywords_plus\`,
\`author_keywords\`, \`authors\`, \`author_appearances\`,
\`authors_of_single_authored_documents\`, \`single_authored_documents\`,
\`documents_per_author\`, \`coauthors_per_document\` and
\`international_coauthorships_percent\`. A figure whose column \`data\`
lacks is \`NA\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\`, \`sep\` or
\`current_year\`.

## References

Aria, M., & Cuccurullo, C. (2017). bibliometrix: An R-tool for
comprehensive science mapping analysis. \*Journal of Informetrics\*,
11(4), 959-975.
[doi:10.1016/j.joi.2017.08.007](https://doi.org/10.1016/j.joi.2017.08.007)

## See also

\[biblio_top()\], \[biblio_trend()\], \[biblio_cited()\]

## Examples

``` r
papers <- data.frame(
  AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
  SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
  PY = c(2020, 2020, 2021, 2022),
  TC = c(10, 0, 5, 2),
  DT = c("ARTICLE", "ARTICLE", "REVIEW", "ARTICLE")
)
biblio_describe(papers, current_year = 2026)
#> Main information: 4 papers
#>                               measure    value percent
#>                        timespan_start    2,020        
#>                          timespan_end    2,022        
#>                               sources        2        
#>                             documents        4        
#>                    annual_growth_rate   -29.29        
#>            average_annual_growth_rate      -25        
#>                  document_average_age     5.25        
#>                citations_per_document     4.25        
#>       citations_per_year_per_document 0.665476        
#>                            references                 
#>                document_type: ARTICLE        3    75.0
#>                 document_type: REVIEW        1    25.0
#>                         keywords_plus                 
#>                       author_keywords                 
#>                               authors        4        
#>                    author_appearances        7        
#>  authors_of_single_authored_documents        2        
#>             single_authored_documents        2    50.0
#>                  documents_per_author        1        
#>                coauthors_per_document     1.75        
#>   international_coauthorships_percent                 
```
