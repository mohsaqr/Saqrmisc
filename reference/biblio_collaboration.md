# Collaboration among authors, in all and by year

The standard indicators of co-authorship, for the whole corpus and for
each year:

\* \`authors_per_paper\`: mean authors per paper (bibliometrix's
"Co-Authors per Doc"); \* \`degree_of_collaboration\`: multi-authored
papers over all papers (Subramanyam, 1983); \* \`collaboration_index\`:
authors of multi-authored papers over multi-authored papers, as
bibliometrix's \`summary()\` computes it; \*
\`collaboration_coefficient\`: \`1 - mean(1 / authors)\`, 0 when every
paper has one author and nearer 1 the more authors share each paper
(Ajiferuke, Burell and Tague, 1988), and \`modified_coefficient\`, the
same times \`authors / (authors - 1)\`, with \`authors\` the distinct
authors of the period, so that it is 1 when every author is on every
paper (Savanur and Srikanth, 2010).

Authors are counted as \[biblio_top()\] counts them.

## Usage

``` r
biblio_collaboration(data, year = "PY", sep = ";", span = NULL)
```

## Arguments

- data:

  A bibliometrix data frame, one row per paper.

- year:

  The publication-year column. Default \`"PY"\`; with \`NULL\`, or when
  \`data\` has no such column, only the row for the whole corpus.

- sep:

  The separator inside a field. Default \`";"\`.

- span:

  The years to describe: the first and the last, such as \`c(1980,
  2025)\`, both included; \`NA\` leaves an end open, as in \`c(2000,
  NA)\`. Papers outside it, and papers without a year, are left out
  before anything is counted, so the result is that of the same call on
  those papers alone. Default \`NULL\`: every paper.

## Value

A \`saqr_biblio\` data frame, one row for \`"all"\` and one per year:
\`period\`, \`papers\` (with at least one author), \`single_authored\`,
\`multi_authored\`, \`authors\`, \`authors_per_paper\`,
\`degree_of_collaboration\`, \`collaboration_index\`,
\`collaboration_coefficient\` and \`modified_coefficient\`.

## Errors

Raises \`saqrmisc_bad_input\` for a bad \`data\` or a missing \`AU\`. A
message counts the papers without authors, which are left out.

## References

Subramanyam, K. (1983). Bibliometric studies of research collaboration:
A review. \*Journal of Information Science\*, 6(1), 33-38.
[doi:10.1177/016555158300600105](https://doi.org/10.1177/016555158300600105)

Ajiferuke, I., Burell, Q., & Tague, J. (1988). Collaborative
coefficient: A single measure of the degree of collaboration in
research. \*Scientometrics\*, 14(5-6), 421-433.
[doi:10.1007/BF02017100](https://doi.org/10.1007/BF02017100)

Savanur, K., & Srikanth, R. (2010). Modified collaborative coefficient:
A new measure for quantifying the degree of research collaboration.
\*Scientometrics\*, 84(2), 365-371.
[doi:10.1007/s11192-009-0100-4](https://doi.org/10.1007/s11192-009-0100-4)

## See also

\[biblio_describe()\], \[biblio_dominance_factor()\]

## Examples

``` r
papers <- data.frame(
  AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
  PY = c(2020, 2020, 2021, 2021)
)
biblio_collaboration(papers)
#> Collaboration: 50.0% of 4 papers multi-authored, 1.75 authors per paper
#>  period papers single_authored multi_authored authors authors_per_paper
#>     all      4               2              2       4              1.75
#>    2020      2               1              1       2              1.50
#>    2021      2               1              1       4              2.00
#>  degree_of_collaboration collaboration_index collaboration_coefficient
#>                      0.5                   1                    0.2917
#>                      0.5                   1                    0.2500
#>                      0.5                   3                    0.3333
#>  modified_coefficient
#>                0.3889
#>                0.5000
#>                0.4444
```
