# Methods for descriptive bibliometric results

Every \`biblio\_\*()\` verb returns a \`saqr_biblio\` object: a data
frame with one row per observation and a title. \`as.data.frame()\`
gives the plain data frame, \`print()\` shows the first rows,
\`summary()\` describes the table and \`plot()\` draws it.

## Usage

``` r
# S3 method for class 'saqr_biblio'
as.data.frame(x, row.names = NULL, optional = FALSE, ..., what = NULL)

# S3 method for class 'saqr_biblio'
print(x, n = 20, ...)

# S3 method for class 'saqr_biblio'
summary(object, ...)

# S3 method for class 'saqr_biblio'
plot(x, ...)
```

## Arguments

- x, object:

  A \`saqr_biblio\` object.

- row.names, optional:

  Unused; present for the generic.

- ...:

  Unused.

- what:

  A second table of the result, by name: \`"fit"\` and \`"zones"\` for
  \[biblio_bradford()\], \`"fit"\` for \[biblio_lotka()\], \`"fit"\` and
  \`"fitted"\` for \[biblio_growth()\]. Default \`NULL\`, the main
  table.

- n:

  Rows to print. Default 20.

## Value

\`as.data.frame()\`: a base data frame, one row per observation, with
the columns the verb documents. \`print()\`: \`x\`, invisibly.
\`summary()\`: a one-row data frame with \`result\`, \`what\`, \`rows\`,
\`columns\` and \`tables\` (the second tables, if any). \`plot()\`: a
\`ggplot\` object.

## Examples

``` r
papers <- data.frame(
  AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
  SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
  PY = c(2020, 2020, 2021, 2022)
)
top <- biblio_top(papers, what = "authors")
as.data.frame(top)
#>   rank   name papers percent_papers percent_total cumulative_percent
#> 1    1  KIM J      3             75      42.85714           42.85714
#> 2    2  LEE A      2             50      28.57143           71.42857
#> 3    3  CHO M      1             25      14.28571           85.71429
#> 4    3 PARK S      1             25      14.28571          100.00000
#>   papers_fractional
#> 1         1.8333333
#> 2         0.8333333
#> 3         1.0000000
#> 4         0.3333333
summary(top)
#>   result    what rows
#> 1    top authors    4
#>                                                                                    columns
#> 1 rank, name, papers, percent_papers, percent_total, cumulative_percent, papers_fractional
#>   tables
#> 1       
plot(top)
```
