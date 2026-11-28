# Lotka's law of author productivity

The number of authors who wrote 1, 2, 3 ... papers, against Lotka's law.
The table and the regression fit are those of \`bibliometrix::lotka()\`:
the exponent \`beta\` and constant from a least-squares line on the
log-log proportions, \`r_squared\`, and its two Kolmogorov-Smirnov
comparisons (with \`beta = 2\`, and with the fitted exponent).

The second table adds \`beta_mle\`, the maximum-likelihood exponent of a
discrete power law over all authors (Clauset, Shalizi and Newman, 2009),
with a Wald interval. It weights every author equally, where the
regression weights every productivity level equally, so it is the better
estimate when a few very productive authors stretch the tail.

Authors are read as bibliometrix reads them here: a missing author list
and an empty author count as one author each.

## Usage

``` r
biblio_lotka(data, sep = ";", conf_level = 0.95, span = NULL)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- sep:

  The separator inside a field. Default \`";"\`.

- conf_level:

  Level of the interval of \`beta_mle\`. Default 0.95.

- span:

  The years to describe: the first and the last, such as \`c(1980,
  2025)\`, both included; \`NA\` leaves an end open, as in \`c(2000,
  NA)\`. Papers outside it, and papers without a year, are left out
  before anything is counted, so the result is that of the same call on
  those papers alone. Default \`NULL\`: every paper.

## Value

A \`saqr_biblio\` data frame, one row per number of papers:
\`papers_written\`, \`authors\`, \`proportion\`, \`theoretical\`
(Lotka's law with exponent 2) and \`fitted\` (with the regression
exponent), the last two summing to 1. A second table, \`as.data.frame(x,
what = "fit")\`, has one row per statistic: \`measure\`, \`value\`,
\`conf_low\`, \`conf_high\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\` or \`conf_level\`, a
missing \`AU\`, or when every author has the same number of papers.

## References

Lotka, A. J. (1926). The frequency distribution of scientific
productivity. \*Journal of the Washington Academy of Sciences\*, 16(12),
317-323.

Clauset, A., Shalizi, C. R., & Newman, M. E. J. (2009). Power-law
distributions in empirical data. \*SIAM Review\*, 51(4), 661-703.
[doi:10.1137/070710111](https://doi.org/10.1137/070710111)

## See also

\[biblio_distribution()\], \[biblio_bradford()\]

## Examples

``` r
papers <- data.frame(AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M", "KIM J;RAO P"))
law <- biblio_lotka(papers)
law
#> Lotka's law: 5 authors; beta 0.792 (regression), 2.216 (maximum likelihood)
#>  papers_written authors proportion theoretical fitted
#>               1       3        0.6     0.76190 0.5234
#>               2       1        0.2     0.19048 0.3022
#>               4       1        0.2     0.04762 0.1745
#> 
#> fit (as.data.frame(x, what = "fit")):
#>              measure    value conf_low conf_high
#>                 beta 0.792481                   
#>             constant  0.49961                   
#>            r_squared     0.75                   
#>   ks_beta2_statistic 0.666667                   
#>     ks_beta2_p_value 0.517551                   
#>  ks_fitted_statistic 0.333333                   
#>    ks_fitted_p_value 0.996255                   
#>             beta_mle  2.21649  1.05585   3.37713
as.data.frame(law, what = "fit")
#>               measure     value conf_low conf_high
#> 1                beta 0.7924813       NA        NA
#> 2            constant 0.4996099       NA        NA
#> 3           r_squared 0.7500000       NA        NA
#> 4  ks_beta2_statistic 0.6666667       NA        NA
#> 5    ks_beta2_p_value 0.5175508       NA        NA
#> 6 ks_fitted_statistic 0.3333333       NA        NA
#> 7   ks_fitted_p_value 0.9962552       NA        NA
#> 8            beta_mle 2.2164906 1.055847  3.377134
```
