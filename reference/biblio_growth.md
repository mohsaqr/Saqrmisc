# The growth of the annual production

Fits exponential growth to the papers per year and gives the yearly
growth rate and the doubling time with confidence intervals. The model
is a Poisson regression of the count on the year with the dispersion
estimated (quasi-Poisson), so a year without papers needs no special
treatment and the intervals widen when the counts scatter more than a
Poisson count would. Two simpler rates stand beside it:

\* \`cagr_percent\`: the compound annual growth rate of bibliometrix's
\`summary()\`, from the first and the last year alone; \*
\`average_growth_percent\`: the average annual growth rate, the mean of
the year-to-year percentage changes, over every pair of consecutive
years whose first year has papers, with the t interval of that mean. A
few papers in the early years make single changes very large, and the
mean with them: read it beside the other two.

The last year of a corpus is often incomplete and pulls the rate down:
compare the result with \`drop_last = TRUE\`.

## Usage

``` r
biblio_growth(
  data,
  year = "PY",
  drop_last = FALSE,
  conf_level = 0.95,
  span = NULL
)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- year:

  The publication-year column. Default \`"PY"\`.

- drop_last:

  Leave the last year out of the fit? Default \`FALSE\`.

- conf_level:

  Level of the intervals. Default 0.95.

- span:

  The years to describe: the first and the last, such as \`c(1980,
  2025)\`, both included; \`NA\` leaves an end open, as in \`c(2000,
  NA)\`. Papers outside it, and papers without a year, are left out
  before anything is counted, so the result is that of the same call on
  those papers alone. Default \`NULL\`: every paper.

## Value

A \`saqr_biblio\` data frame, one row per measure: \`measure\`,
\`value\`, \`conf_low\`, \`conf_high\`. The measures: \`years\`,
\`papers\`, \`cagr_percent\`, \`average_growth_percent\`,
\`growth_percent_per_year\`, \`doubling_time_years\` (an interval
reaching \`Inf\` when no growth cannot be ruled out) and \`dispersion\`.
A second table, \`as.data.frame(x, what = "fitted")\`, has one row per
year: \`year\`, \`papers\`, \`fitted\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\`, a missing year column
or fewer than three years. Warns \`saqrmisc_no_converge\` when the
regression does not converge.

## See also

\[biblio_trend()\], \[biblio_describe()\]

## Examples

``` r
papers <- data.frame(PY = rep(2015:2024, times = c(2, 3, 3, 5, 6, 8, 11, 13, 18, 22)))
grown <- biblio_growth(papers)
grown
#> Growth 2015 to 2024: 30.04% a year (95% interval 27.80 to 32.32)
#>                  measure     value conf_low conf_high
#>                    years        10                   
#>                   papers        91                   
#>             cagr_percent     30.53                   
#>   average_growth_percent   31.8184  16.8003   46.8365
#>  growth_percent_per_year   30.0383  27.7985   32.3173
#>      doubling_time_years   2.63897  2.47524   2.82589
#>               dispersion 0.0310342                   
#> 
#> fitted (as.data.frame(x, what = "fitted")):
#>  year papers fitted
#>  2015      2  2.131
#>  2016      3  2.771
#>  2017      3  3.604
#>  2018      5  4.686
#>  2019      6  6.094
#>  2020      8  7.924
#>  2021     11 10.305
#>  2022     13 13.400
#>  2023     18 17.425
#>  2024     22 22.659
as.data.frame(grown, what = "fitted")
#>    year papers    fitted
#> 1  2015      2  2.131125
#> 2  2016      3  2.771278
#> 3  2017      3  3.603721
#> 4  2018      5  4.686216
#> 5  2019      6  6.093874
#> 6  2020      8  7.924367
#> 7  2021     11 10.304709
#> 8  2022     13 13.400063
#> 9  2023     18 17.425209
#> 10 2024     22 22.659437
```
