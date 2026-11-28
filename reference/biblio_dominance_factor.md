# Authors' dominance factor

For each author who is first author of a multi-authored paper, the
dominance factor of Kumar and Kumar (2008): the multi-authored papers
the author leads, over all the author's multi-authored papers. The table
is that of \`bibliometrix::dominance()\`: the \`n\` such authors with
most papers, ordered by dominance factor.

## Usage

``` r
biblio_dominance_factor(data, n = 10, sep = ";", span = NULL, every = NULL)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- n:

  How many authors, taken by number of papers. Default 10.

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

A \`saqr_biblio\` data frame, one row per author: \`author\`,
\`dominance_factor\`, \`papers\`, \`single_authored\`,
\`multi_authored\`, \`first_authored\` (multi-authored papers as first
author), \`rank_papers\` and \`rank_dominance\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\`, a missing \`AU\` or a
bad \`n\`. Unlike bibliometrix, a paper without authors does not turn
the single-authored counts into \`NA\`, and asking for more authors than
there are returns those there are.

## References

Kumar, S., & Kumar, S. (2008). Collaboration in research productivity in
oil seed research institutes of India. In \*Proceedings of the Fourth
International Conference on Webometrics, Informetrics and
Scientometrics\*.

## See also

\[biblio_top()\], \[biblio_dominance()\]

## Examples

``` r
papers <- data.frame(AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"))
biblio_dominance_factor(papers)
#> Dominance factor of the 2 first authors with most papers
#>  author dominance_factor papers single_authored multi_authored first_authored
#>   KIM J              0.5      3               1              2              1
#>   LEE A              0.5      2               0              2              1
#>  rank_papers rank_dominance
#>            1              1
#>            2              1
```
