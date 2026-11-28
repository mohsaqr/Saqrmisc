# Bradford's law: the core sources

Ranks the sources by papers and cuts them into Bradford's three zones,
each holding about a third of the papers: zone 1 is the core. The table,
the zones and the fit of the cumulative papers on the log of the rank
are those of \`bibliometrix::bradford()\`, which reads \`SO\` as it is
written. One case differs on purpose: when the core alone holds two
thirds of the papers there is no zone 2, where bibliometrix 5.5.0
relabels the core as zone 2.

## Usage

``` r
biblio_bradford(data, span = NULL)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- span:

  The years to describe: the first and the last, such as \`c(1980,
  2025)\`, both included; \`NA\` leaves an end open, as in \`c(2000,
  NA)\`. Papers outside it, and papers without a year, are left out
  before anything is counted, so the result is that of the same call on
  those papers alone. Default \`NULL\`: every paper.

## Value

A \`saqr_biblio\` data frame, one row per source: \`source\`, \`rank\`,
\`papers\`, \`cumulative_papers\` and \`zone\`. Two more tables:
\`as.data.frame(x, what = "zones")\`, one row per zone (\`zone\`,
\`sources\`, \`percent_sources\`, \`papers\`, \`percent_papers\`), and
\`as.data.frame(x, what = "fit")\`, one row per statistic (\`measure\`,
\`value\`): \`intercept\`, \`slope\`, \`r_squared\`, \`multiplier\`
(Bradford's \`k\`, the mean ratio of sources between consecutive zones;
\`NA\` when a zone is empty), \`ks_statistic\` and \`ks_p_value\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\`, a missing \`SO\`, or
fewer than two sources.

## References

Bradford, S. C. (1934). Sources of information on specific subjects.
\*Engineering\*, 137, 85-86.

## See also

\[biblio_top()\], \[biblio_dominance()\], \[biblio_lotka()\]

## Examples

``` r
papers <- data.frame(SO = c(rep("JOURNAL A", 6), rep("JOURNAL B", 3), "JOURNAL C", "JOURNAL D", "JOURNAL E"))
core <- biblio_bradford(papers)
core
#> Bradford's law: 5 sources; the core is 1 (20.0%) with 50.0% of the papers
#>     source rank papers cumulative_papers   zone
#>  JOURNAL A    1      6                 6 Zone 1
#>  JOURNAL B    2      3                 9 Zone 2
#>  JOURNAL C    3      1                10 Zone 3
#>  JOURNAL D    4      1                11 Zone 3
#>  JOURNAL E    5      1                12 Zone 3
#> 
#> zones (as.data.frame(x, what = "zones")):
#>    zone sources percent_sources papers percent_papers
#>  Zone 1       1              20      6             50
#>  Zone 2       1              20      3             25
#>  Zone 3       3              60      3             25
#> 
#> fit (as.data.frame(x, what = "fit")):
#>       measure    value
#>     intercept  6.14633
#>         slope  3.60697
#>     r_squared  0.99141
#>    multiplier        2
#>  ks_statistic      0.2
#>    ks_p_value 0.999965
as.data.frame(core, what = "zones")
#>     zone sources percent_sources papers percent_papers
#> 1 Zone 1       1              20      6             50
#> 2 Zone 2       1              20      3             25
#> 3 Zone 3       3              60      3             25
```
