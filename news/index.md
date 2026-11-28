# Changelog

## Saqrmisc 0.9.22

### Descriptive bibliometrics: `biblio()` and the `biblio_*()` verbs

[`biblio()`](https://pak.dynasite.org/Saqrmisc/reference/biblio.md)
describes a bibliometrix data frame in one call; fourteen verbs give
each table on its own. Every result is a tidy data frame with
[`print()`](https://rdrr.io/r/base/print.html),
[`summary()`](https://rdrr.io/r/base/summary.html),
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html). The
counts follow bibliometrix’s own rules, so its numbers are reproduced
exactly (checked value by value against `biblioAnalysis()`,
[`summary()`](https://rdrr.io/r/base/summary.html), `dominance()`,
`lotka()`, `bradford()` and `Hindex()` of bibliometrix 5.5.0), and they
run in seconds on millions of papers.

- [`biblio()`](https://pak.dynasite.org/Saqrmisc/reference/biblio.md):
  every table at once, the fields worked on side by side with `cores`.
- Every verb takes `span`, the first and last year to describe
  (`span = c(1980, 2025)`; `NA` leaves an end open).
- `every` gives a table for each period of that many years, stacked
  under a column `period` (`every = 10` for decades): in
  [`biblio_top()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_top.md),
  [`biblio_describe()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_describe.md),
  [`biblio_threshold()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_threshold.md),
  [`biblio_dominance()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_dominance.md),
  [`biblio_distribution()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_distribution.md),
  [`biblio_cited()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_cited.md),
  [`biblio_countries()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_countries.md),
  [`biblio_hindex()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_hindex.md),
  [`biblio_dominance_factor()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_dominance_factor.md)
  and
  [`biblio()`](https://pak.dynasite.org/Saqrmisc/reference/biblio.md).
- [`biblio_describe()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_describe.md):
  the main information, with percentages.
- [`biblio_top()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_top.md):
  the most frequent sources, authors (with fractional counts),
  institutions, countries, keywords or document types, with the share of
  the papers and the cumulative share.
- [`biblio_threshold()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_threshold.md):
  how many sources, authors or keywords have at least n papers, and the
  share they hold.
- [`biblio_distribution()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_distribution.md):
  papers per author, per source, citations per paper, with summary
  statistics.
- [`biblio_dominance()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_dominance.md):
  concentration (Gini, Herfindahl-Hirschman, top shares, entries holding
  half the papers), with bootstrap intervals on several cores (`boot`,
  `cores`).
- [`biblio_trend()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_trend.md):
  the annual production, or the top entries by year with their rank and
  citations per paper.
- [`biblio_growth()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_growth.md):
  yearly growth rate and doubling time with confidence intervals
  (quasi-Poisson regression), beside bibliometrix’s compound rate and
  the average annual growth rate.
- [`biblio_collaboration()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_collaboration.md):
  degree of collaboration, collaboration index, collaboration
  coefficient and its modified form, in all and by year.
- [`biblio_lotka()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_lotka.md):
  Lotka’s law as bibliometrix fits it, plus the maximum-likelihood
  exponent with an interval.
- [`biblio_bradford()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_bradford.md):
  Bradford’s zones and fit. One difference from bibliometrix 5.5.0: when
  the core alone holds two thirds of the papers, the core stays zone 1.
- [`biblio_hindex()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_hindex.md):
  h-, g- and m-index of authors or sources.
- [`biblio_dominance_factor()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_dominance_factor.md):
  authors’ dominance factor.
- [`biblio_cited()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_cited.md):
  the most cited papers.
- [`biblio_countries()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_countries.md):
  corresponding authors’ countries with single- and multiple-country
  papers and citations.
- Two further differences from bibliometrix, both documented in the help
  pages: a paper with no author list is left out of
  [`biblio_collaboration()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_collaboration.md)
  (not counted as single-authored), and
  [`biblio_dominance_factor()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_dominance_factor.md)
  gives counts, not `NA`, when an author list is missing.

## Saqrmisc 0.9.21

- `output = "all"` is now the default of
  [`authors_clean()`](https://pak.dynasite.org/Saqrmisc/reference/authors_clean.md),
  [`keywords_clean()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_clean.md),
  [`keywords_merge()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_merge.md),
  [`institutions_clean()`](https://pak.dynasite.org/Saqrmisc/reference/institutions_clean.md)
  and
  [`institutions_merge()`](https://pak.dynasite.org/Saqrmisc/reference/institutions_merge.md)
  (breaking): the columns as they came in are kept as `_ORIGINAL` beside
  the cleaned ones, with `AU_ID`, `check_authors` and `AU_UN_ID`. Pass
  `output = "minimal"` for the cleaned columns alone.

## Saqrmisc 0.9.20

- [`keywords_merge()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_merge.md)
  and
  [`institutions_merge()`](https://pak.dynasite.org/Saqrmisc/reference/institutions_merge.md)
  gain `merge_column` (default `"merge"`): the column of `yes`/`no`
  answers to apply, for a sheet that carries several, such as
  `merge_column = "merge_KB"`. Several columns are read in order of
  precedence: with `merge_column = c("merge_KB", "merge_LLM")` the first
  column with an answer decides each row.

## Saqrmisc 0.9.18

### `institutions_clean()` redesigned (breaking), new `institutions_merge()`

- [`institutions_clean()`](https://pak.dynasite.org/Saqrmisc/reference/institutions_clean.md)
  returns the data frame with `AU_UN` written, ready for bibliometrix,
  like
  [`authors_clean()`](https://pak.dynasite.org/Saqrmisc/reference/authors_clean.md)
  and
  [`keywords_clean()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_clean.md);
  the `saqr_institutions` object, its methods and
  `institutions_changes()` are gone. `output = "all"` adds `AU_UN_ID`
  (OpenAlex IDs).
- `level = "confirmed"` (default) applies only what OpenAlex settles,
  plus names from address text written differently made one;
  `level = "all"` merges nothing and writes a sheet like the keyword
  sheet;
  [`institutions_merge()`](https://pak.dynasite.org/Saqrmisc/reference/institutions_merge.md)
  brings it back (`by = "merge"` or `"edit"`).
- OpenAlex is asked 100 DOIs per request, ten requests at a time at most
  ten a second, and its answers are cached on disk (`cache`), one file
  per round of requests, so a stopped run resumes.
- Web of Science author lists before an address
  (`[KIM, J; LEE, A] UNIV OULU`) are dropped before the addresses are
  split.
- [`suggest_merges()`](https://pak.dynasite.org/Saqrmisc/reference/suggest_merges.md)
  no longer takes institutions.
- `keywords_clean(level = "all")` returns the data invisibly.

## Saqrmisc 0.9.17

- `keywords_clean(level = "all")` finds candidates four more ways, each
  named in `source`: `word order` (`PSYCHOLOGY, CLINICAL`), `ngram`
  (OpenRefine’s 2-gram fingerprint), `stem` (Porter, with SnowballC) and
  `initials` (`NLP` for `NATURAL LANGUAGE PROCESSING` without brackets
  in the data). On 94,000 keywords they add about 20 s. SnowballC is a
  suggested package; without it `stem` is skipped with a message.

## Saqrmisc 0.9.16

- The keyword sheet of 0.9.15 is withdrawn; the sheet is the one of
  0.9.13, with two changes:
  - no `name` rows: each row’s `name` column says which keyword its
    group becomes;
  - cleanup removes invisible characters (zero-width joiners and spaces,
    soft hyphens) and turns no-break and other odd spaces into plain
    spaces, so a keyword that looks identical to another is one keyword,
    not a `confirmed` row.
- The sheet has no `merge` column: the person or model checking it adds
  one, with yes or no on every row. The prompt is shorter and says so.

## Saqrmisc 0.9.14

- [`authors_clean()`](https://pak.dynasite.org/Saqrmisc/reference/authors_clean.md)
  matches record IDs ignoring case: bibliometrix writes the EID as
  `2-S2.0-...`, the Scopus exports as `2-s2.0-...`, and no paper
  matched.

## Saqrmisc 0.9.13

- `keywords_clean(level = "all")` merges nothing: it returns the data
  unchanged and only writes the sheet; every merge happens in
  [`keywords_merge()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_merge.md).
- `keywords_merge(by = "edit")` applies keywords rewritten in another
  tool (OpenRefine clustering) against the untouched `keyword_backup`;
  the sheet lists every keyword in `min_papers` or more papers, grouped
  or `single`.
- Keyword cleaning is about the author keywords (`DE`, the default); the
  examples and README no longer use `ID`.

## Saqrmisc 0.9.12

### `keywords_clean()` redesigned (breaking), new `keywords_merge()`

- Returns the data frame itself; only papers whose keywords change are
  rewritten, the others keep their text exactly. Nothing is ever
  deleted.
- Cleans the author keywords (`DE`, the default). Works on the distinct
  keywords and rewrites papers by lookup: about 2 million papers in
  minutes.
- `level = "confirmed"` (default): cleanup, brackets, your `replace`
  tables, and spelling variants (case, punctuation, accents, hyphens,
  spaces, plurals, in word order).
- `level = "all"` merges nothing: it returns the data unchanged and
  writes every merge to a `decisions` sheet (`.xlsx` or `.csv`) for
  review outside R: one group per `name`, rows `confirmed` or
  `needs_revision` (keywords in `min_papers`, default 5, or more papers
  spelled alike by MinHash on character trigrams, or acronyms with their
  bracketed long forms), an empty `merge` column, a `keyword_backup`
  copy, and a prompt for a model beside it.
- [`keywords_merge()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_merge.md)
  brings the checked sheet back into the data: `by = "merge"` reads the
  `yes` / `no` answers, `by = "edit"` reads keywords rewritten in
  another tool (OpenRefine clustering) against the untouched
  `keyword_backup`. The sheet lists every keyword in `min_papers` or
  more papers, grouped or `single`, so the other tool can cluster them
  all.
- Removed: the `saqr_keywords` class and methods, `keywords_changes()`,
  `merge_similar`, `expand_acronyms` and `drop`; acronyms are no longer
  expanded without review.

## Saqrmisc 0.9.11

### Fewer dependencies

- Imports are now `dplyr`, `ggplot2`, `gt`, `tidyr` and `rlang` (plus
  base `grid`, `stats`, `grDevices`, `utils`).
- Moved to Suggests, each checked where it is used
  (`saqrmisc_missing_package` names what to install): `latents`,
  `bootnet`, `qgraph`, `mgm`, `BayesFactor`, `vcd`, `gridExtra`.
- Removed: `magrittr` (`%>%` comes from dplyr), `tibble` (mosaic tables
  are data frames), `effsize` and `effectsize` (Cohen’s d and eta
  squared in base R, equal to both to 4.4e-16), and the unused Suggests
  `scales`, `roxygen2`, `devtools`.
- [`mosaic_analysis()`](https://pak.dynasite.org/Saqrmisc/reference/mosaic_analysis.md)
  tables are data frames instead of tibbles, with the same values.

## Saqrmisc 0.9.10

### `authors_clean()` redesigned (breaking)

- Returns the data frame itself, `AU` (and `AF`, when present)
  rewritten, ready for bibliometrix. Only authors merged by Scopus ID
  change; others keep their spelling exactly. No more `"KIM J (2)"`
  numbering.
- The Scopus author IDs are given as `ids` (exports, a folder, or a data
  frame) and matched by record ID (`record_id`, default `"eid"`).
  Replaces `scopus`, `author_ids` and `eid`.
- `level = "confirmed"` (default, Scopus ID only, offline) or
  `"needs_decision"` (plus ORCID candidates in a `decisions` sheet,
  applied once marked `merge`). Replaces `openalex` and `review`.
- `output = "all"` adds `AU_ORIGINAL`, `AU_ID` and `check_authors`; the
  default adds nothing.
- The spelling is chosen from `data`, never one with letters lost.
- Removed: the `saqr_authors` class and its methods,
  `authors_changes()`, `authors_check()`,
  [`review_sheet()`](https://pak.dynasite.org/Saqrmisc/reference/review_sheet.md)
  for authors.

## Saqrmisc 0.9.9

### Author and keyword cleaning for bibliometric data

- The cleaners are named by what they clean:
  [`authors_clean()`](https://pak.dynasite.org/Saqrmisc/reference/authors_clean.md),
  [`keywords_clean()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_clean.md),
  [`institutions_clean()`](https://pak.dynasite.org/Saqrmisc/reference/institutions_clean.md),
  each with a `_changes()` verb (`authors_changes()`,
  `keywords_changes()`, `institutions_changes(source =)`) and
  `authors_check()`.
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) gives
  the cleaned papers.

- [`authors_clean()`](https://pak.dynasite.org/Saqrmisc/reference/authors_clean.md)
  reads the Scopus author IDs from `data` when `scopus` is left out and
  `data` has them (column `author_ids`, default `"Author(s) ID"`).

- `authors_changes()` and `authors_check()` give every changed person
  and the merges to check from an
  [`authors_clean()`](https://pak.dynasite.org/Saqrmisc/reference/authors_clean.md)
  result. [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  loses its `check` argument.

- OpenAlex lookups no longer sleep until a spent daily request budget
  resets (a 429 asking for hours): the request fails at once, the
  cleaners warn `saqrmisc_openalex_failed` (“request limit reached, try
  again in N hours”) and fall back, also when every request fails.

- New
  [`authors_clean()`](https://pak.dynasite.org/Saqrmisc/reference/authors_clean.md)
  rewrites the author field of a bibliometric data frame from the Scopus
  author IDs in the raw Scopus CSV exports: one spelling per person
  (accents kept), different people sharing a spelling numbered
  (`"KIM J (2)"`), generational suffixes and HTML entities repaired.
  With `openalex = TRUE` it asks OpenAlex, by DOI, for every author’s
  ORCID and joins Scopus IDs whose papers carry the same ORCID; authors
  without a Scopus ID take their OpenAlex ID. Names never merge anyone:
  a merge whose spellings do not look like one name is flagged
  `check = TRUE`. `review_sheet(x, file)` writes the merges to
  `.csv`/`.xlsx`; a merge marked `split` there is undone by
  `authors_clean(review = file)`.
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) gives
  the cleaned data (with an aligned `AU_ID` column), `what = "changes"`
  the audit and `what = "authors"` one row per author per paper. Uses
  httr2 (Suggests).

- [`review_sheet()`](https://pak.dynasite.org/Saqrmisc/reference/review_sheet.md)
  is now generic, with methods for merge proposals and for
  [`authors_clean()`](https://pak.dynasite.org/Saqrmisc/reference/authors_clean.md)
  results.

- New
  `keywords_clean(data, columns, replace, drop, merge_similar, expand_acronyms)`
  cleans keyword columns (`DE`, `ID`) term by term: text cleanup,
  acronyms in brackets, unambiguous standalone acronyms expanded, your
  `OLD`/`NEW` tables (data frames or `.csv`/`.xlsx` files, applied in
  order; later rows override earlier ones, with a
  `saqrmisc_replace_conflict` warning), similar spellings merged,
  dropped keywords, and each keyword once per paper.
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) gives
  the cleaned data, `what = "changes"` the audit and `what = "terms"`
  the keyword frequencies. Reading `.xlsx` uses readxl (Suggests).

- New
  [`institutions_clean()`](https://pak.dynasite.org/Saqrmisc/reference/institutions_clean.md)
  names each paper’s institutions by OpenAlex institution ID
  (ROR-backed) and resolves the rest from the `C1` addresses (addresses
  OpenAlex linked elsewhere, then the institution part of the address);
  adds `AU_UN` and `AU_UN_ID`, with `what = "institutions"` and
  `what = "addresses"` tables.
  [`suggest_merges()`](https://pak.dynasite.org/Saqrmisc/reference/suggest_merges.md)
  on its result reviews only the names OpenAlex did not identify, with
  an institution prompt for
  [`ask_ai()`](https://pak.dynasite.org/Saqrmisc/reference/ask_ai.md),
  and `institutions_clean(replace = )` applies the review.

- OpenAlex requests now also retry on HTTP 500, 502 and 504.

- New four-step review of keyword merges; nothing is merged until
  accepted:
  [`suggest_merges()`](https://pak.dynasite.org/Saqrmisc/reference/suggest_merges.md)
  finds possible merges (spelling, word order, word endings, acronyms,
  and meaning through Sentence-BERT embeddings from the sbert package)
  with evidence, the pairs closest in meaning (`cosine`) first;
  `ask_ai(merges, model, key, url, instructions)` has a language model
  judge each pair through any OpenAI-compatible server or Anthropic, and
  continues a stopped run when called again, giving every pair the AI’s
  `decision` (accept or reject when at least 80% sure, else check),
  which `keywords_clean(replace = merges)` applies directly;
  [`review_sheet()`](https://pak.dynasite.org/Saqrmisc/reference/review_sheet.md)
  writes an Excel sheet (or a `.csv`, with the AI’s answers in
  `<name>_ai.csv`, for work in other programs; `;`-separated copies read
  back too) where your `decision_2` overrules the AI’s, with a blind
  sample;
  [`review_report()`](https://pak.dynasite.org/Saqrmisc/reference/review_report.md)
  reports the decisions and the AI’s agreement with you (Wilson
  interval); and `keywords_clean(replace = "review.xlsx")` applies the
  accepted pairs. Uses httr2, jsonlite and writexl (Suggests).

## Saqrmisc 0.9.8

### Clustering plots are ggplot objects

- [`plot_clustering()`](https://pak.dynasite.org/Saqrmisc/reference/plot_clustering.md)
  and [`plot()`](https://rdrr.io/r/graphics/plot.default.html) on a
  [`clustering()`](https://pak.dynasite.org/Saqrmisc/reference/clustering.md)
  result now return the plots instead of drawing them: one type gives a
  ggplot object, several give a `saqr_plots` list, named by type, that
  draws each when printed. This follows latents 0.8.8, whose
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods
  return ggplot objects.
- New types: `"parallel"` and `"pairs"` (group `"clusters"`) and
  `"tree"` (group `"selection"`).
- Requires latents \>= 0.8.8.

## Saqrmisc 0.9.7

### Clustering module rebuilt on latents 0.8.6

- [`clustering()`](https://pak.dynasite.org/Saqrmisc/reference/clustering.md)
  fits every candidate through
  [`latents::enumerate_lpa()`](https://pak.dynasite.org/latents/reference/enumerate_lpa.html)
  (one candidate is a grid of one) and returns the BIC-best fit. The
  result is now a `latents` fit with class
  `c("saqr_clustering", "multilpa")`, so
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
  [`latents::diagnostics()`](https://pak.dynasite.org/latents/reference/diagnostics.html),
  [`latents::get_results()`](https://pak.dynasite.org/latents/reference/get_results.html)
  and [`predict()`](https://rdrr.io/r/stats/predict.html) work on it
  directly.
- [`summary()`](https://rdrr.io/r/base/summary.html) returns one row per
  candidate with `aic`, `bic`, `icl`, `entropy`, `boundary`, `delta_bic`
  and `selected` (was `best`). `icl` is no longer `NA` for a single
  model.
- [`fitted()`](https://rdrr.io/r/stats/fitted.values.html) matches
  columns by name, not position.
- Progress is reported with
  [`message()`](https://rdrr.io/r/base/message.html). The latents
  single-level notice no longer leaks into the output.
- New checks: non-numeric or constant `vars` raise `saqrmisc_bad_input`;
  `scaling` and `na_action` are matched arguments.
- [`plot_clustering()`](https://pak.dynasite.org/Saqrmisc/reference/plot_clustering.md)
  takes `type` and passes `...` (e.g. `scale = "standardized"`) to
  latents. Plot descriptions come from
  [`latents::plot_views()`](https://pak.dynasite.org/latents/reference/plot_views.html).
- **Removed** (use the verbs above): `cluster()`, `cluster_fit()`,
  `get_cluster_assignments()`/`cluster_assignments()` -\>
  [`fitted()`](https://rdrr.io/r/stats/fitted.values.html);
  `compare_models()`/`cluster_compare()`, `model_comparison_table()`/
  `cluster_compare_table()`, `list_models()`/`cluster_models()`,
  `get_best_model()`/`cluster_best()` -\>
  [`summary()`](https://rdrr.io/r/base/summary.html);
  `cluster_diagnostics()`/`cluster_stability()` -\>
  [`latents::diagnostics()`](https://pak.dynasite.org/latents/reference/diagnostics.html);
  `generate_cluster_report()`/`cluster_report()` -\>
  [`print()`](https://rdrr.io/r/base/print.html)/[`summary()`](https://rdrr.io/r/base/summary.html).
- Requires latents \>= 0.8.6.

## Saqrmisc 0.9.4

### Systematic clustering plots

- New `plot_clustering(results, type, model, scale)`: one verb for every
  figure of a
  [`clustering()`](https://pak.dynasite.org/Saqrmisc/reference/clustering.md)
  result. `type` takes any mix of plot names, group names, or `"all"`:
  - `"clusters"`: `profile`, `heatmap`, `distribution`, `sizes`.
  - `"diagnostics"`: `certainty` (with relative entropy), `avepp`
    (average posterior probability), `projection` (principal
    components).
  - `"selection"`: `bic`, `aic`, `icl`, with the best model circled.
- One plot returns a ggplot; several return a `clustering_plots` object
  that draws every plot when printed and lists its contents via
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html).
- New
  [`clustering_plot_types()`](https://pak.dynasite.org/Saqrmisc/reference/clustering_plot_types.md)
  returns the catalogue as a data.frame.
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) on a
  [`clustering()`](https://pak.dynasite.org/Saqrmisc/reference/clustering.md)
  result now draws through
  [`plot_clustering()`](https://pak.dynasite.org/Saqrmisc/reference/plot_clustering.md)
  and takes the same `type`, `model`, and `scale`. **Behaviour
  changes:** the default `type` is `"clusters"` (was `"profile"`);
  `"comparison"` is now `"selection"` (see below); `"barchart"` is no
  longer a [`plot()`](https://rdrr.io/r/graphics/plot.default.html) type
  (still available in `plot_model()`).
- `model` accepts one or more model names or `"all"`. Cluster and
  diagnostic plots are drawn once per model (named `"<model>/<type>"`);
  selection plots once. `type = "all"` draws **every plot for every
  fitted model** unless `model` narrows it.
- Plots use the Okabe-Ito palette and pair colour with shape or
  position. The heatmap colours standardised distance from the overall
  mean, so variables in different units are comparable, and labels the
  actual means.

## Saqrmisc 0.9.3

### Stratified (faceted) mosaic analysis

- [`mosaic_analysis()`](https://pak.dynasite.org/Saqrmisc/reference/mosaic_analysis.md)
  gains `by =`, which fits the `var1` x `var2` table separately within
  each level of a third variable and draws one mosaic panel per stratum.
  This is the standard check for effect modification and for Simpson’s
  paradox, where a pooled association weakens, vanishes or reverses
  inside every subgroup.
  - Category filtering (`min_count`) is applied to the **pooled** table
    before splitting, so every panel shows the same rows and columns.
  - The residual colour scale is **shared** across panels, so a given
    shade means the same standardized deviation everywhere.
  - Panel strips carry the stratum size, since panels are drawn equal
    width.
- New `by_label`, `min_stratum_n`, `p_adjust`, `facet_ncol`,
  `facet_show_n` and `seed` arguments. Per-stratum p-values are
  corrected for multiplicity (Benjamini-Hochberg by default) and
  reported beside the raw values.
- A stratified fit gains class `mosaic_stratified` and the fields
  `strata_summary`, `strata_residuals`, `strata_table` and
  `overall_summary`, the last pairing the pooled test with a
  Cochran-Mantel-Haenszel test of the association conditional on the
  stratifier.
- New [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  method for `mosaic_analysis` objects, so results are reached with
  `as.data.frame(fit, what = "strata")` rather than by indexing into the
  object. `what` accepts “summary”, “table”, “residuals”, “strata” and
  “overall”.
- New [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) methods for
  stratified fits.
- `seed` makes the Monte-Carlo Fisher p-value reproducible and restores
  the caller’s RNG stream on exit.

### Tile labels

- `tile_label = "count_percent"` prints the count with its percentage on
  a second line, e.g. `3,391` over `(29.8%)`. The percentage follows
  `percentage_base` (“total”, “row” or “column”) and, under
  stratification, is computed within each panel. A two-line label is
  required to clear roughly twice the tile height of a one-line label
  before it is drawn, so it is suppressed in tiles too short to hold it
  rather than spilling over the edge.

### Bug fixes

- A stratum in which a category is unobserved no longer produces `NaN`
  statistics. The test now runs on the non-empty core of the table
  (giving the correct degrees of freedom) while residuals are padded
  back onto the shared category grid so panels stay aligned. Affected
  strata are named in a warning.
- Category labels are fitted to the panel width when faceting: long
  names wrap and labels that would overprint a neighbour are suppressed.
  Un-stratified plots are unaffected.

### Shiny app

- New “Stratify / facet” control, “Strata” tab (per-group tests, plus
  pooled vs conditional), and per-group residuals.
- Plot size can now be set either as the whole canvas or per panel, with
  the resulting canvas size reported; both downloads follow the same
  size.
- Warnings raised during a fit (low expected counts, dropped strata) are
  shown in the interface instead of being suppressed.

## Saqrmisc 0.9.2

- Added `cluster()` as a short alias for
  [`clustering()`](https://pak.dynasite.org/Saqrmisc/reference/clustering.md).
- Added optional `cluster_*` aliases for the existing clustering
  helpers. All original function names remain unchanged.
- Fixed
  [`clustering()`](https://pak.dynasite.org/Saqrmisc/reference/clustering.md)
  model comparisons by storing the scalar fitted log-likelihood instead
  of each model’s variable-length iteration history.
- [`clustering()`](https://pak.dynasite.org/Saqrmisc/reference/clustering.md)
  now stores a comparison table containing BIC, AIC, and ICL.
  `plot(..., type = "all")` plots each criterion separately, while
  `"bic"`, `"aic"`, and `"icl"` can be requested individually.
- Information-criterion plots now place the number of clusters on the
  x-axis and draw one line per covariance model.
- Corrected MoEClust information-criterion ranking so larger values
  select the best model.
- Preserved both the complete input data and the complete-case analysis
  data in clustering results.
- `get_cluster_assignments()` now preserves rows omitted during
  complete-case fitting and marks their assignments and probabilities as
  `NA`.
- Added a tidy interface:
  [`summary()`](https://rdrr.io/r/base/summary.html) returns a ranked
  model tibble, [`fitted()`](https://rdrr.io/r/stats/fitted.values.html)
  returns original rows with fitted clusters, and
  `get_best_model(..., what = "fit")` extracts the raw MoEClust fit.
- `plot(..., type = "all")` now means every plot for every fitted model.
  Added `plot_best_model()` and `plot_model()` for focused plotting.

## Saqrmisc 0.9.1

- [`mosaic_analysis()`](https://pak.dynasite.org/Saqrmisc/reference/mosaic_analysis.md)
  no longer draws the variable-name axis titles by default, which
  previously overprinted the category labels (especially next to thin
  categories). Set `show_varnames = TRUE` to restore them.

## Saqrmisc 0.1.0

### Initial Release

This is the initial release of the Saqrmisc package, providing
comprehensive tools for data analysis and visualization.

#### New Features

- **Model-Based Clustering Analysis** (`run_full_moe_analysis`)
  - Comprehensive MoEClust analysis with all 14 covariance models
  - Robust error handling for failed model convergence
  - Dual-scale outputs (original and scaled data)
  - Profile plots and summary tables
- **Statistical Comparison Analysis** (`generate_comparison_plots`)
  - Automated comparison plots using ggbetweenstats
  - Support for stratified analysis by additional variables
  - Quality control with automatic exclusion of small categories
  - Flexible output options (plots and tables)
- **Categorical Variable Analysis** (`mosaic_analysis`)
  - Comprehensive mosaic plot analysis
  - Chi-square testing with effect size calculation (Cramér’s V)
  - Quality filtering for minimum observation counts
  - Detailed summary tables with percentages
- **Helper Functions**
  - `view_results()` for easy visualization of clustering results

#### Documentation

- Comprehensive README with installation instructions and examples
- Detailed function documentation with roxygen2
- Introduction vignette with complete workflow examples
- Package website configuration with pkgdown

#### Infrastructure

- GitHub Actions workflow for continuous integration
- Test suite with testthat framework
- Proper package structure with all required files
- MIT license and citation information

#### Dependencies

- Core: MoEClust, mclust, dplyr, ggplot2, ggstatsplot, vcd, grid,
  tibble, rlang, gridExtra, gt, janitor, prcr, ggcharts, MASS, tidyverse
- Suggested: testthat, knitr, rmarkdown, devtools, roxygen2
