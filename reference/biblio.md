# Describe a corpus: every descriptive table in one call

Runs the descriptive verbs on a bibliometrix data frame and returns
their tables together: the main information, the annual production and
its growth, collaboration, the most cited papers, countries, Lotka's and
Bradford's laws, h-indices, and for each field (sources, authors,
institutions, countries, keywords, Keywords Plus, document types) its
ranking, thresholds, concentration, distribution and trend. A table
whose columns \`data\` lacks is left out, and a message says which.

Each field is read once and its tables are built from that reading; with
\`cores\` above 1 the fields are worked on side by side.

## Usage

``` r
biblio(
  data,
  what = NULL,
  n = 20,
  min_papers = c(1, 2, 5, 10, 20, 50, 100),
  top = c(0.01, 0.05, 0.1),
  current_year = as.numeric(format(Sys.Date(), "%Y")),
  references = TRUE,
  cores = 1,
  sep = ";",
  span = NULL,
  every = NULL
)

# S3 method for class 'saqr_biblio_report'
as.data.frame(x, row.names = NULL, optional = FALSE, ..., what = "describe")

# S3 method for class 'saqr_biblio_report'
summary(object, ...)

# S3 method for class 'saqr_biblio_report'
print(x, ...)

# S3 method for class 'saqr_biblio_report'
plot(x, what = "describe", ...)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- what:

  The fields to describe. Default \`NULL\`: every field of
  \[biblio_top()\] whose column \`data\` has.

- n:

  Rows in each ranking. Default 20.

- min_papers:

  The thresholds: whole numbers of 1 or more. Default \`c(1, 2, 5, 10,
  20, 50, 100)\`.

- top:

  The top shares to report, as proportions of entries. Default \`c(0.01,
  0.05, 0.10)\`.

- current_year:

  The year ages and citations per year are counted to. Default: this
  year, as bibliometrix does.

- references:

  Count the distinct cited references (\`CR\`)? Default \`TRUE\`. It is
  the slow part on a large corpus; \`FALSE\` gives \`NA\`.

- cores:

  Processes to work on the fields with. Default 1. The result does not
  depend on it. Windows runs on one.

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

- x, object:

  A \`saqr_biblio_report\` object.

- row.names, optional:

  Unused; present for the generic.

- ...:

  Unused.

## Value

A \`saqr_biblio_report\`: the tables, each a \`saqr_biblio\` data frame
as its own verb returns it. \`print()\` lists them; \`summary()\` gives
one row per table (\`table\`, \`result\`, \`what\`, \`rows\`,
\`title\`); \`as.data.frame(x, what = "top_sources")\` gives one table
as a plain data frame (default \`"describe"\`), and \`plot(x, what =
...)\` its figure. The tables are named \`describe\`, \`production\`,
\`growth\`, \`collaboration\`, \`cited\`, \`countries\`, \`lotka\`,
\`bradford\`, \`dominance_factor\`, \`hindex_authors\`,
\`hindex_sources\`, \`distribution_citations\`, and \`top\_\<field\>\`,
\`threshold\_\<field\>\`, \`dominance\_\<field\>\`,
\`distribution\_\<field\>\` and \`trend\_\<field\>\` for each field.
With \`every\`, also \`periods_describe\` and
\`periods_top\_\<field\>\`: the main information and the ranking of each
period.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\` or argument, or a
\`what\` that is not a field. Warns \`saqrmisc_serial\` when \`cores\`
is above 1 on Windows.

## See also

\[biblio_describe()\], \[biblio_top()\], \[biblio_threshold()\],
\[biblio_dominance()\], \[biblio_distribution()\], \[biblio_trend()\],
\[biblio_growth()\], \[biblio_collaboration()\], \[biblio_lotka()\],
\[biblio_bradford()\], \[biblio_hindex()\], \[biblio_cited()\],
\[biblio_countries()\], \[biblio_dominance_factor()\]

## Examples

``` r
papers <- data.frame(
  AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M", "KIM J;RAO P"),
  SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A", "JOURNAL C"),
  PY = c(2020, 2020, 2021, 2022, 2022),
  TC = c(10, 0, 5, 2, 1),
  DE = c("CHATBOT; LEARNING", "CHATBOT", NA, "LEARNING; TUTORING", "CHATBOT")
)
report <- biblio(papers, current_year = 2026)
#> biblio: 2 table(s) left out: `data` has no column(s) SR; bibliometrix::metaTagExtraction() adds AU_CO, AU1_CO and SR; `data` has no column(s) AU1_CO, AU_CO; bibliometrix::metaTagExtraction() adds AU_CO, AU1_CO and SR
report
#> Bibliometric description of 5 papers: 25 tables
#>  table                  rows
#>  describe               19  
#>  production              3  
#>  growth                  7  
#>  collaboration           4  
#>  lotka                   3  
#>  bradford                3  
#>  dominance_factor        2  
#>  hindex_authors          5  
#>  hindex_sources          3  
#>  distribution_citations  5  
#>  top_sources             3  
#>  threshold_sources       7  
#>  dominance_sources      10  
#>  distribution_sources    2  
#>  trend_sources           9  
#>  top_authors             5  
#>  threshold_authors       7  
#>  dominance_authors      10  
#>  distribution_authors    3  
#>  trend_authors          15  
#>  top_keywords            3  
#>  threshold_keywords      7  
#>  dominance_keywords     10  
#>  distribution_keywords   3  
#>  trend_keywords          9  
#>  title                                                                      
#>  Main information: 5 papers                                                 
#>  Annual production: 5 papers, 2020 to 2022                                  
#>  Growth 2020 to 2022: -0.00% a year (95% interval -98.77 to 8057.79)        
#>  Collaboration: 60.0% of 5 papers multi-authored, 1.80 authors per paper    
#>  Lotka's law: 5 authors; beta 0.792 (regression), 2.216 (maximum likelihood)
#>  Bradford's law: 3 sources; the core is 1 (33.3%) with 60.0% of the papers  
#>  Dominance factor of the 2 first authors with most papers                   
#>  h-index of authors: 5 of 5                                                 
#>  h-index of sources: 3 of 3                                                 
#>  Citations per paper: 5 papers, mean 3.60, median 2, maximum 10             
#>  Top sources: 3 of 3, 5 appearances in 5 papers                             
#>  Sources with at least n papers: 3 entries, 5 appearances                   
#>  Concentration of sources: 3 entries, 5 appearances                         
#>  Papers per entry of sources: 3 entries, mean 1.67, median 1, maximum 3     
#>  The 3 most frequent sources by year, 2020 to 2022                          
#>  Top authors: 5 of 5, 9 appearances in 5 papers                             
#>  Authors with at least n papers: 5 entries, 9 appearances                   
#>  Concentration of authors: 5 entries, 9 appearances                         
#>  Papers per entry of authors: 5 entries, mean 1.80, median 1, maximum 4     
#>  The 5 most frequent authors by year, 2020 to 2022                          
#>  Top keywords: 3 of 3, 6 appearances in 5 papers                            
#>  Keywords with at least n papers: 3 entries, 6 appearances                  
#>  Concentration of keywords: 3 entries, 6 appearances                        
#>  Papers per entry of keywords: 3 entries, mean 2.00, median 2, maximum 3    
#>  The 3 most frequent keywords by year, 2020 to 2022                         
#> One table: as.data.frame(x, what = "<table>"); its figure: plot(x, what = "<table>")
summary(report)
#>                     table           result      what rows
#> 1                describe         describe    corpus   19
#> 2              production            trend documents    3
#> 3                  growth           growth documents    7
#> 4           collaboration    collaboration   authors    4
#> 5                   lotka            lotka   authors    3
#> 6                bradford         bradford   sources    3
#> 7        dominance_factor dominance_factor   authors    2
#> 8          hindex_authors           hindex   authors    5
#> 9          hindex_sources           hindex   sources    3
#> 10 distribution_citations     distribution citations    5
#> 11            top_sources              top   sources    3
#> 12      threshold_sources        threshold   sources    7
#> 13      dominance_sources        dominance   sources   10
#> 14   distribution_sources     distribution   sources    2
#> 15          trend_sources            trend   sources    9
#> 16            top_authors              top   authors    5
#> 17      threshold_authors        threshold   authors    7
#> 18      dominance_authors        dominance   authors   10
#> 19   distribution_authors     distribution   authors    3
#> 20          trend_authors            trend   authors   15
#> 21           top_keywords              top  keywords    3
#> 22     threshold_keywords        threshold  keywords    7
#> 23     dominance_keywords        dominance  keywords   10
#> 24  distribution_keywords     distribution  keywords    3
#> 25         trend_keywords            trend  keywords    9
#>                                                                          title
#> 1                                                   Main information: 5 papers
#> 2                                    Annual production: 5 papers, 2020 to 2022
#> 3          Growth 2020 to 2022: -0.00% a year (95% interval -98.77 to 8057.79)
#> 4      Collaboration: 60.0% of 5 papers multi-authored, 1.80 authors per paper
#> 5  Lotka's law: 5 authors; beta 0.792 (regression), 2.216 (maximum likelihood)
#> 6    Bradford's law: 3 sources; the core is 1 (33.3%) with 60.0% of the papers
#> 7                     Dominance factor of the 2 first authors with most papers
#> 8                                                   h-index of authors: 5 of 5
#> 9                                                   h-index of sources: 3 of 3
#> 10              Citations per paper: 5 papers, mean 3.60, median 2, maximum 10
#> 11                              Top sources: 3 of 3, 5 appearances in 5 papers
#> 12                    Sources with at least n papers: 3 entries, 5 appearances
#> 13                          Concentration of sources: 3 entries, 5 appearances
#> 14      Papers per entry of sources: 3 entries, mean 1.67, median 1, maximum 3
#> 15                           The 3 most frequent sources by year, 2020 to 2022
#> 16                              Top authors: 5 of 5, 9 appearances in 5 papers
#> 17                    Authors with at least n papers: 5 entries, 9 appearances
#> 18                          Concentration of authors: 5 entries, 9 appearances
#> 19      Papers per entry of authors: 5 entries, mean 1.80, median 1, maximum 4
#> 20                           The 5 most frequent authors by year, 2020 to 2022
#> 21                             Top keywords: 3 of 3, 6 appearances in 5 papers
#> 22                   Keywords with at least n papers: 3 entries, 6 appearances
#> 23                         Concentration of keywords: 3 entries, 6 appearances
#> 24     Papers per entry of keywords: 3 entries, mean 2.00, median 2, maximum 3
#> 25                          The 3 most frequent keywords by year, 2020 to 2022
as.data.frame(report, what = "top_authors")
#>   rank   name papers percent_papers percent_total cumulative_percent
#> 1    1  KIM J      4             80      44.44444           44.44444
#> 2    2  LEE A      2             40      22.22222           66.66667
#> 3    3  CHO M      1             20      11.11111           77.77778
#> 4    3 PARK S      1             20      11.11111           88.88889
#> 5    3  RAO P      1             20      11.11111          100.00000
#>   papers_fractional
#> 1         2.3333333
#> 2         0.8333333
#> 3         1.0000000
#> 4         0.3333333
#> 5         0.5000000
plot(report, what = "top_authors")
```
