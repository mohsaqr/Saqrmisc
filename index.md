# Saqrmisc

A comprehensive R package for statistical analysis, data transformation,
and visualization with publication-ready outputs. All functions use a
consistent quoted-string API and support multiple output formats (gt,
plain, markdown, latex, kable).

## Table of Contents

- [Installation](#installation)
- [Correlation Analysis](#correlation-analysis)
  - [correlations()](#correlations)
  - [correlation_matrix()](#correlation_matrix)
- [Group Comparisons](#group-comparisons)
  - [compare_groups()](#compare_groups)
- [Descriptive Statistics](#descriptive-statistics)
  - [descriptive_table()](#descriptive_table)
  - [categorical_table()](#categorical_table)
  - [auto_describe()](#auto_describe)
- [Data Transformation](#data-transformation)
  - [center()](#center)
  - [standardize()](#standardize)
  - [scale_vars()](#scale_vars)
  - [reverse_code()](#reverse_code)
- [Missing Data](#missing-data)
  - [missing_analysis()](#missing_analysis)
  - [replace_missing()](#replace_missing)
- [Outlier Analysis](#outlier-analysis)
  - [outlier_check()](#outlier_check)
  - [replace_outliers()](#replace_outliers)
- [Normality Testing](#normality-testing)
  - [normality_check()](#normality_check)
- [Clustering](#clustering)
  - [clustering()](#clustering-1)
  - [plot_clustering()](#clustering-1)
- [Network Analysis](#network-analysis)
  - [estimate_single_network()](#estimate_single_network)
  - [compare_networks()](#compare_networks)
- [Categorical Analysis](#categorical-analysis)
  - [mosaic_analysis()](#mosaic_analysis)
- [Bibliometric Data](#bibliometric-data)
  - [authors_clean()](#authors_clean)
  - [keywords_clean()](#keywords_clean)
  - [institutions_clean()](#institutions_clean-and-institutions_merge)
  - [Reviewing keyword merges](#reviewing-keyword-merges)
- [AI Interpretation](#ai-interpretation)
  - [pass()](#pass)
- [Output Formats](#output-formats)
- [Vectorized Functions](#vectorized-functions)
- [Citation](#citation)

------------------------------------------------------------------------

## Installation

``` r

devtools::install_github("mohsaqr/Saqrmisc")
library(Saqrmisc)
```

Installing Saqrmisc brings only `dplyr`, `ggplot2`, `gt`, `tidyr` and
`rlang`. Each feature below needs its own package, installed only if you
use it; without it, the function stops and names the package to install.

| Feature | Install |
|----|----|
| [`clustering()`](https://pak.dynasite.org/Saqrmisc/reference/clustering.md), [`plot_clustering()`](https://pak.dynasite.org/Saqrmisc/reference/plot_clustering.md) | `remotes::install_github("mohsaqr/latents")` |
| [`estimate_single_network()`](https://pak.dynasite.org/Saqrmisc/reference/estimate_single_network.md), [`estimate_grouped_networks()`](https://pak.dynasite.org/Saqrmisc/reference/estimate_grouped_networks.md) | `install.packages(c("bootnet", "qgraph", "mgm"))` |
| [`compare_networks()`](https://pak.dynasite.org/Saqrmisc/reference/compare_networks.md) | `install.packages("NetworkComparisonTest")` |
| [`compare_groups()`](https://pak.dynasite.org/Saqrmisc/reference/compare_groups.md) plots / `bayesian = TRUE` / `equivalence = TRUE` | `install.packages(c("gridExtra", "BayesFactor", "TOSTER"))` |
| `mosaic_analysis(plot_style = "classic")` | `install.packages("vcd")` |
| `authors_clean(level = "needs_decision")`, [`institutions_clean()`](https://pak.dynasite.org/Saqrmisc/reference/institutions_clean.md) with OpenAlex | `install.packages("httr2")` |
| `.xlsx` sheets in the bibliometric cleaners | `install.packages(c("readxl", "writexl"))` |

------------------------------------------------------------------------

## Correlation Analysis

### `correlations()`

Full pairwise correlation table with coefficients, CIs, t-statistics,
df, p-values, and sample sizes.

``` r

correlations(data, Vars = NULL, type = "bivariate", method = "pearson",
             p_adjust = "none", ci_level = 0.95, min_r = NULL, sig_only = FALSE,
             multilevel = FALSE, id = NULL, between = FALSE, group_by = NULL,
             include = NULL, exclude = NULL, digits = 3, format = "gt")
```

| Parameter    | Description                                   | Default       |
|--------------|-----------------------------------------------|---------------|
| `Vars`       | Variables to correlate (`NULL` = all numeric) | `NULL`        |
| `type`       | `"bivariate"`, `"partial"`, `"semi-partial"`  | `"bivariate"` |
| `method`     | `"pearson"`, `"spearman"`, `"kendall"`        | `"pearson"`   |
| `p_adjust`   | `"none"`, `"bonferroni"`, `"holm"`, `"fdr"`   | `"none"`      |
| `min_r`      | Show only correlations above this threshold   | `NULL`        |
| `sig_only`   | Show only significant correlations            | `FALSE`       |
| `multilevel` | Within-cluster correlations (requires `id`)   | `FALSE`       |
| `group_by`   | Stratified correlations by group              | `NULL`        |

``` r

correlations(mtcars, Vars = c("mpg", "hp", "wt"))
correlations(mtcars, Vars = c("mpg", "hp", "wt"), type = "partial", sig_only = TRUE)
```

**Returns:** List with `$table`, `$data`, `$n_pairs`, `$n_significant`.

------------------------------------------------------------------------

### `correlation_matrix()`

Publication-ready correlation matrix with significance stars and
optional heatmap.

``` r

correlation_matrix(data, Vars = NULL, type = "bivariate", method = "pearson",
                   triangle = "lower", diagonal = "dash", show_n = FALSE,
                   show_ci = FALSE, show_p = FALSE, p_adjust = "none",
                   stars = TRUE, heatmap = FALSE, digits = 2, format = "gt")
```

| Parameter  | Description                    | Default   |
|------------|--------------------------------|-----------|
| `triangle` | `"lower"`, `"upper"`, `"full"` | `"lower"` |
| `show_ci`  | Display confidence intervals   | `FALSE`   |
| `show_n`   | Display pairwise sample sizes  | `FALSE`   |
| `heatmap`  | Generate heatmap visualization | `FALSE`   |

``` r

correlation_matrix(mtcars, Vars = c("mpg", "hp", "wt", "qsec"), show_ci = TRUE)
```

**Returns:** List with `$table`, `$correlation_matrix`, `$p_matrix`,
`$heatmap`.

------------------------------------------------------------------------

## Group Comparisons

### `compare_groups()`

Compare groups using t-tests, ANOVA, or nonparametric alternatives with
publication-ready tables and plots. Automatically selects the
appropriate test based on group count and data properties.

``` r

compare_groups(data, category, Vars = NULL, repeat_category = NULL,
               compare_by = NULL, compare_mode = "between", type = "auto",
               posthoc = TRUE, posthoc_method = "games-howell",
               bayesian = FALSE, equivalence = FALSE, equivalence_bounds = NULL,
               pivot = FALSE, pivot_stat = "mean", format = "gt")
```

| Parameter | Description | Default |
|----|----|----|
| `category` | Grouping variable (required) | – |
| `Vars` | Numeric variables to compare (`NULL` = all) | `NULL` |
| `type` | `"auto"`, `"p"` (parametric), `"np"` (nonparametric), `"bayes"` | `"auto"` |
| `posthoc` | Compute post-hoc tests (3+ groups) | `TRUE` |
| `posthoc_method` | `"games-howell"` or `"tukey"` | `"games-howell"` |
| `bayesian` | Compute Bayes Factors | `FALSE` |
| `equivalence` | Perform TOST equivalence testing | `FALSE` |
| `repeat_category` | Stratify analysis by this variable | `NULL` |
| `pivot` | Compact table with categories as columns | `FALSE` |
| `pivot_stat` | `"mean"`, `"mean_sd"`, `"median"`, `"n"` | `"mean"` |
| `compare_by` | Factors to test within each category | `NULL` |
| `compare_mode` | `"between"` or `"within"` | `"between"` |

``` r

# Two-group comparison (t-test)
results <- compare_groups(mtcars, category = "am", Vars = c("mpg", "hp"))

# ANOVA with post-hoc
results <- compare_groups(mtcars, category = "cyl", Vars = c("mpg", "hp"))
```

**Returns:** List with `$summary_table`, `$summary_data`, `$plots`,
`$pivot_table`, `$within_table`.

#### Pivot Tables

Compact summary with category levels as columns and a `p (ES)` column:

``` r

results <- compare_groups(df, category = "group", Vars = c("x", "y"),
                          pivot = TRUE, pivot_stat = "mean_sd")
results$pivot_table
```

#### Within-Group Analysis

Test whether factors have effects within each category level:

``` r

results <- compare_groups(df, category = "llm", Vars = "score",
                          compare_by = c("pronoun", "support"),
                          compare_mode = "within")
results$within_table
```

------------------------------------------------------------------------

## Descriptive Statistics

### `descriptive_table()`

Flexible summary statistics table with selectable statistics.

``` r

descriptive_table(data, Vars = NULL,
                  stats = c("n", "mean", "sd", "median", "min", "max"),
                  group_by = NULL, overall = FALSE, labels = NULL,
                  digits = 3, format = "gt")
```

| Parameter | Description | Default |
|----|----|----|
| `stats` | Statistics to include (see below) | `c("n","mean","sd","median","min","max")` |
| `group_by` | Compute statistics by group | `NULL` |
| `overall` | Include overall/total row | `FALSE` |
| `labels` | Named vector of variable labels | `NULL` |

**Available statistics:** `n`, `missing`, `missing_pct`, `mean`, `sd`,
`se`, `var`, `median`, `min`, `max`, `range`, `iqr`, `q1`, `q3`,
`skewness`, `kurtosis`, `cv`

``` r

descriptive_table(mtcars, Vars = c("mpg", "hp", "wt"), group_by = "cyl", overall = TRUE)
```

------------------------------------------------------------------------

### `categorical_table()`

Frequency and cross-tabulation tables with optional chi-square test.

``` r

categorical_table(data, var, by = NULL, chi_square = FALSE,
                  cramers_v = FALSE, group_by = NULL, format = "gt")
```

``` r

categorical_table(mtcars, var = "cyl", by = "am", chi_square = TRUE, cramers_v = TRUE)
```

------------------------------------------------------------------------

### `auto_describe()`

Automatically detects variable types and produces appropriate summaries
for each.

``` r

auto_describe(data, group_by = NULL, format = "gt")
```

**Returns:** List with `$numeric`, `$categorical`, `$variable_types`.

------------------------------------------------------------------------

## Data Transformation

All transformation functions add new columns with a configurable suffix
and support group-wise operations via `group_by`. Each has a `_vec()`
variant for use in
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html).

### `center()`

Mean centering (grand-mean or group-mean).

``` r

center(data, Vars, suffix = "_c", group_by = NULL)
```

``` r

center(mtcars, Vars = c("mpg", "hp"), group_by = "cyl")
```

------------------------------------------------------------------------

### `standardize()`

Z-score standardization.

``` r

standardize(data, Vars, suffix = "_z", group_by = NULL)
```

------------------------------------------------------------------------

### `scale_vars()`

Scale by standard deviation or rescale to a custom range.

``` r

scale_vars(data, Vars, method = "sd", range = c(0, 1), suffix = "_s", group_by = NULL)
```

| Parameter | Description                                  | Default   |
|-----------|----------------------------------------------|-----------|
| `method`  | `"sd"` (divide by SD) or `"range"` (min-max) | `"sd"`    |
| `range`   | Target range for `"range"` method            | `c(0, 1)` |

------------------------------------------------------------------------

### `reverse_code()`

Reverse code items for Likert scales. Auto-detects or accepts explicit
`min`/`max`.

``` r

reverse_code(data, Vars, min = NULL, max = NULL, suffix = "_r")
```

``` r

reverse_code(df, Vars = c("item2", "item5"), min = 1, max = 5)
```

------------------------------------------------------------------------

## Missing Data

### `missing_analysis()`

Comprehensive missing data diagnostics including patterns, Little’s MCAR
test, and visualizations.

``` r

missing_analysis(data, Vars = NULL, pattern_plot = TRUE,
                 mcar_test = TRUE, correlations = FALSE, digits = 2)
```

**Returns:** List with `$summary`, `$patterns`, `$mcar`, `$plot`.

------------------------------------------------------------------------

### `replace_missing()`

Simple imputation by mean or median, with optional group-wise
computation.

``` r

replace_missing(data, Vars, method = "mean", group_by = NULL, suffix = "_imp")
```

| Parameter | Description                                        | Default  |
|-----------|----------------------------------------------------|----------|
| `method`  | `"mean"` or `"median"`                             | `"mean"` |
| `suffix`  | Suffix for new column (`NULL` to replace in-place) | `"_imp"` |

------------------------------------------------------------------------

## Outlier Analysis

### `outlier_check()`

Detect outliers using multiple methods.

``` r

outlier_check(data, Vars, method = "zscore", threshold = 3,
              flag = TRUE, plot = TRUE)
```

| Parameter | Description | Default |
|----|----|----|
| `method` | `"zscore"`, `"iqr"`, `"percentile"`, `"mahalanobis"` | `"zscore"` |
| `threshold` | Detection threshold (method-dependent) | `3` |

**Returns:** List with `$summary`, `$data`, `$outlier_indices`, `$plot`.

------------------------------------------------------------------------

### `replace_outliers()`

Treat outliers by winsorizing, replacing with NA, or substituting with
median/mean.

``` r

replace_outliers(data, Vars, method = "winsorize", threshold = 0.05,
                 suffix = "_treated")
```

| Parameter | Description                                 | Default       |
|-----------|---------------------------------------------|---------------|
| `method`  | `"winsorize"`, `"na"`, `"median"`, `"mean"` | `"winsorize"` |

------------------------------------------------------------------------

## Normality Testing

### `normality_check()`

Shapiro-Wilk test, skewness, kurtosis, Q-Q plots, and histograms.

``` r

normality_check(data, Vars, digits = 3)
```

**Returns:** List with `$summary`, `$plots`, `$overall`.

------------------------------------------------------------------------

## Clustering

### `clustering()`

Latent profile clustering with the
[latents](https://github.com/mohsaqr/latents) package. Fits every
combination of profile counts and covariance structures (the 14 mclust
codes, EII through VVV) and keeps the one with the lowest BIC.

``` r

clustering(data, vars, n_profiles, models = "VVI",
           scaling = "standardize", n_starts = 10, seed = NULL,
           na_action = "omit", verbose = TRUE)
```

| Parameter | Description | Default |
|----|----|----|
| `n_profiles` | Profile count(s), e.g. `3` or `2:5` (alias `n_clusters`) | required |
| `models` | Covariance codes, e.g. `c("EEE", "VVI")`, or `"all"` | `"VVI"` |
| `scaling` | `"standardize"`, `"center"`, `"minmax"`, `"none"` | `"standardize"` |

``` r

fit <- clustering(mtcars, vars = c("mpg", "hp", "wt"), n_profiles = 2:4,
                  models = c("EEE", "VVI"))
fit                    # the selected model
summary(fit)           # every candidate, with delta BIC
as.data.frame(fit)     # profile means
fitted(fit)            # input data with profile and posteriors
plot(fit)              # profile plots; see clustering_plot_types()
plot(fit, type = "diagnostics")
```

The result is a `latents` fit, so `latents::diagnostics(fit)`,
`latents::get_results(fit, what)` and
[`predict()`](https://rdrr.io/r/stats/predict.html) work on it directly.

------------------------------------------------------------------------

## Network Analysis

### `estimate_single_network()`

Estimate psychological networks using EBICglasso regularized partial
correlations.

``` r

estimate_single_network(df, Vars = NULL, layout = "circle",
                        default = "EBICglasso", verbose = TRUE,
                        compute_centrality = TRUE)
```

**Returns:** Object with `$plot`, `$centrality`, `$edges`,
`$network_obj`.

------------------------------------------------------------------------

### `compare_networks()`

Estimate and compare networks between groups.

``` r

compare_networks(data, group_var, variables = NULL,
                 method = "EBICglasso", layout = "circle")
```

------------------------------------------------------------------------

## Categorical Analysis

### `mosaic_analysis()`

Mosaic plot with chi-square test and Cramer’s V.

``` r

mosaic_analysis(data, var1, var2, show_percentages = TRUE,
                percentage_base = "total")
```

**Returns:** Object with `$plot`, `$chi_test`, `$cramers_v`, `$summary`.

------------------------------------------------------------------------

## Bibliometric Data

### `authors_clean()`

Gives each person one spelling in `AU` (and `AF`) by Scopus author ID,
and returns `M` itself, ready for bibliometrix. bibliometrix drops the
Scopus author IDs when it builds `M`, so they are supplied as `ids`: the
raw Scopus CSV exports `M` was built from (a folder of them, the files,
or a data frame read from them). They are matched to the papers by
record ID (the EID), then by author position.

``` r

authors_clean(data, ids, record_id = "eid", authors = "AU", full_names = "AF",
              year = "PY", level = c("confirmed", "needs_decision"),
              decisions = NULL, doi = "DI", mailto = NULL,
              output = c("all", "minimal"))
```

| Argument | What it does |
|----|----|
| `level = "confirmed"` | Default. Only one Scopus ID = one person; no network, a few seconds |
| `level = "needs_decision"` | The confirmed merges, plus Scopus IDs sharing an ORCID (OpenAlex) once you accept them in `decisions` |
| `output = "all"` | Default; `"minimal"` adds nothing. Adds `AU_ORIGINAL`, `AU_ID` (Scopus IDs in author order) and `check_authors` (`YES` for a paper with an author whose merged spellings look unlike, e.g. `ENDRASS B` / `LUGRIN B`) |

A person’s spelling is the most frequent in `M`, then the most recent,
then the longest; a spelling with letters lost (`KAI Z` for `KACIC Z`)
is never chosen. Authors not merged keep their spelling, and people who
share a spelling under different IDs are left as they are.

``` r

M1 <- authors_clean(M, ids = "scopus_exports")    # the folder of raw Scopus CSV exports
```

A message gives the counts and says why any paper was left untouched.
The columns as they came in are kept beside the cleaned ones
(`AU_ORIGINAL`, `AF_ORIGINAL`), with `AU_ID` and `check_authors`:

``` r

subset(M1, check_authors == "YES")                # the papers to look at
M1 <- authors_clean(M, ids = "scopus_exports", output = "minimal")   # AU and AF rewritten, nothing added
```

To add the ORCID merges, run with `level = "needs_decision"`: the first
run writes the candidates to `decisions` and applies none; write `merge`
in `decision` for the right ones and run the same call again.

``` r

M2 <- authors_clean(M, ids = "scopus_exports", level = "needs_decision",
                    decisions = "author_decisions.xlsx")
```

### `keywords_clean()` and `keywords_merge()`

Gives each concept one keyword in the author keywords (`DE`) and returns
`M`, ready for bibliometrix. It works on the distinct keywords, never
deletes one, and rewrites only the papers whose keywords change.

``` r

keywords_clean(data, columns = "DE", level = c("confirmed", "all"), decisions = NULL,
               min_papers = 5, replace = NULL, titles = "TI", output = c("all", "minimal"))
keywords_merge(data, decisions, columns = "DE", replace = NULL, output = c("all", "minimal"))
```

| Argument | What it does |
|----|----|
| `level = "confirmed"` | Default. Only what is certain: case, punctuation, accents, hyphens, spaces and plurals (`CHAT BOT` / `CHAT-BOTS` / `CHATBOT`, in word order), brackets (`(S)`, `(NLP)`) and your `replace` tables |
| `level = "all"` | Merges nothing: returns `M` unchanged and writes every merge to the `decisions` sheet, with a prompt for a model beside it |
| `min_papers` | Only keywords in this many papers or more go to the sheet. Default 5 |
| `replace` | Your `OLD`/`NEW` table: a data frame or a `.csv`/`.xlsx` file; several are applied in order |
| `output = "all"` | Default; `"minimal"` adds nothing. Adds `DE_ORIGINAL` |

``` r

M1 <- keywords_clean(M)                                             # confirmed only

keywords_clean(M, level = "all", decisions = "keyword_decisions.xlsx")         # the sheet only; merges nothing
# ... a person or a model fills in `merge` (yes / no) ...
M2 <- keywords_merge(M, decisions = "keyword_decisions.xlsx")
```

The sheet has one group per `name` (the keyword the group becomes): its
`confirmed` merges and its `needs_revision` candidates; nothing is
merged until
[`keywords_merge()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_merge.md)
(keywords spelled alike, found by MinHash on character trigrams without
comparing all pairs, and acronyms with their long forms from brackets in
the data). Columns: `group`, `name`, `keyword`, `keyword_backup` (the
copy
[`keywords_merge()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_merge.md)
matches on), `status`, `merge`, `papers`, `source`, `example` (a title
using the keyword). Every keyword in `min_papers` or more papers is in
the sheet, in a group or alone (`single`), so OpenRefine can also
cluster the whole list.
[`keywords_merge()`](https://pak.dynasite.org/Saqrmisc/reference/keywords_merge.md)
reads the sheet one of two ways. `by = "merge"` (default): a
`needs_revision` row marked `yes` is merged, a `confirmed` row marked
`no` is kept apart. `by = "edit"`: each keyword whose `keyword` was
rewritten (by OpenRefine clustering, say) becomes the new text, matched
on the untouched `keyword_backup`.

``` r
M2 <- keywords_merge(M, decisions = "keyword_decisions.xlsx", by = "edit")
``` The prompt (`keyword_decisions_prompt.txt`, and a `prompt` tab in the `.xlsx`) tells a model what `yes` and `no` mean, with examples. A small local model is a first pass, not a judge: `qwen3-vl-4b` agreed with a person on 17 of 20 test pairs and merged a narrower term (`SMART CHATBOT` into `CHATBOT`).

### `institutions_clean()` and `institutions_merge()`

Gives each institution one name in `AU_UN` and returns `M`, the way `authors_clean()` uses Scopus author IDs. The confirmed steps: the institutions OpenAlex links to each paper's authors (by OpenAlex institution ID); for papers OpenAlex does not cover, an address OpenAlex linked on another paper, then the institution part of the address (a university before a college, before an institute or company) if it is the name of one institution OpenAlex knows; what is left keeps its written name, with names written differently (case, punctuation, accents, spaces) made one. Two institutions OpenAlex keeps apart are never merged; two that share a name get their country code (`NORTHEASTERN UNIVERSITY, US` / `, CN`).

```r
M1 <- institutions_clean(M)                                      # confirmed only; adds AU_UN_ID (OpenAlex IDs), keeps AU_UN_ORIGINAL
M1 <- institutions_clean(M, output = "minimal")                  # AU_UN only

institutions_clean(M, level = "all", decisions = "institution_decisions.xlsx")   # the sheet only
# ... a person or a model adds `merge` (yes / no) ...
M2 <- institutions_merge(M, decisions = "institution_decisions.xlsx")
```

OpenAlex is asked 100 DOIs per request, ten requests at a time and at
most ten a second, and its answers are kept in a cache folder (`cache`,
by default under `tools::R_user_dir("Saqrmisc")`), so a second run, or a
run that stopped, asks only for the papers not asked yet. The sheet is
the keyword sheet for institutions: `group`, `name`, `institution`,
`institution_backup`, `status` (`confirmed`, `needs_revision`,
`single`), `papers`, `openalex_id`, `source`, `example` (an address).
Candidates come from the same sources as keywords; an identified
institution is always the `name` of its group.
`institutions_merge(by = "edit")` reads names edited in OpenRefine
against `institution_backup`.

### All three at once

Each cleaner returns `M`, so the whole cleaning is one pipe:

``` r

cleaned <- M |>
  authors_clean(ids = "scopus_exports") |>
  keywords_clean() |>
  institutions_clean()
```

### Reviewing merges with an AI in R

For a small corpus, keyword variants can also be reviewed with an AI
from R, in four steps. It compares candidate pairs exhaustively, so for
a large corpus use `keywords_clean(level = "needs_decision")` above.
Nothing is merged until it is accepted.

``` r

merges <- suggest_merges(keywords_clean(M))        # 1. find possible merges
merges <- ask_ai(merges, model = "gpt-5-mini")      # 2. the AI fills `decision`
review_sheet(merges, "keyword_review.xlsx")         # 3. you overrule it in `decision_2`
review_report("keyword_review.xlsx")                #    what was decided, AI agreement
keywords <- keywords_clean(M, replace = c("replace_kw.xlsx", "sanitized2-csv.xlsx",
                                          "keyword_review.xlsx"))   # 4. apply, after your own tables
```

| Function | Arguments |
|----|----|
| [`suggest_merges()`](https://pak.dynasite.org/Saqrmisc/reference/suggest_merges.md) | `data`, `columns = "DE"`, `skip = NULL` (earlier review sheets), `meaning = TRUE` |
| [`ask_ai()`](https://pak.dynasite.org/Saqrmisc/reference/ask_ai.md) | `x`, `model`, `key = NULL`, `url = NULL`, `instructions = NULL`, `again = NULL` |
| [`review_sheet()`](https://pak.dynasite.org/Saqrmisc/reference/review_sheet.md) | `x`, `file` (`.xlsx` or `.csv`) |
| [`review_report()`](https://pak.dynasite.org/Saqrmisc/reference/review_report.md) | `file` |

- **Meaning.** With [sbert](https://github.com/sonsoleslp/sbert)
  installed, each pair gets a `cosine` (how close the two are in
  meaning, from Sentence-BERT embeddings), the closest come first, and
  synonyms that share no spelling (`HUMAN-COMPUTER INTERFACE` /
  `HUMAN-MACHINE INTERFACE`) are suggested too. The cosine only orders
  the pairs: it cannot read acronyms or word order (`TEXT TO SPEECH` /
  `SPEECH TO TEXT` is 0.97), so the AI and you decide. `meaning = FALSE`
  works without sbert.
- **Any model.** A `claude-*` model goes to Anthropic
  (`ANTHROPIC_API_KEY`), a `gemini-*` model to Google (`GEMINI_API_KEY`
  or `GOOGLE_API_KEY`), anything else to OpenAI (`OPENAI_API_KEY`) or to
  the server in `url`, such as Ollama on your own computer:
  `url = "http://localhost:11434/v1"`. A key can also be given as `key`;
  it is never saved.
- **No field built in.** The model works out the field from the titles.
  Tell it more in one sentence:
  `instructions = "The papers are on chatbots in education."`
- **Stops safely.** Run
  [`ask_ai()`](https://pak.dynasite.org/Saqrmisc/reference/ask_ai.md)
  again on its result to continue a stopped run; `again = "unsure"` with
  a stronger model asks only about the doubtful pairs.
- **Two decisions.** `decision` is the AI’s: `accept` or `reject` when
  it is at least 80% sure, else `check`. Write yours in `decision_2`
  (`accept`, `reject` or `check`) and correct `name` where needed. Where
  `decision_2` is filled it wins; where it is empty the AI’s stands. One
  in ten AI decisions is shown blind, so
  [`review_report()`](https://pak.dynasite.org/Saqrmisc/reference/review_report.md)
  can say how often the AI is right.

------------------------------------------------------------------------

### Descriptive bibliometrics: `biblio()` and the `biblio_*()` verbs

[`biblio()`](https://pak.dynasite.org/Saqrmisc/reference/biblio.md)
describes a bibliometrix data frame in one call and returns every table;
each table also has its own verb. The counts follow bibliometrix’s own
rules, so the numbers are those of `biblioAnalysis()`,
[`summary()`](https://rdrr.io/r/base/summary.html), `dominance()`,
`lotka()`, `bradford()` and `Hindex()`, and they take seconds on
millions of papers.

``` r

report <- biblio(M, cores = 8)                       # every table; fields worked on side by side
report                                               # lists the tables
as.data.frame(report, what = "top_sources")          # one table as a plain data frame
plot(report, what = "bradford")                      # its figure
```

Every verb takes `span`, the years to describe:
`biblio(M, span = c(1980, 2025))`, or `c(2000, NA)` for an open end.

`every` gives the same table for each period, stacked under a column
`period`: `biblio_top(M, what = "sources", n = 10, every = 10)` is the
top ten sources of each decade, `biblio_describe(M, every = 10)` the
main information of each, and `biblio(M, every = 10)` adds both to the
report.

``` r

biblio_describe(M)                                   # the main information, with percentages
biblio_top(M, what = "sources", n = 20)              # also authors, institutions, countries, keywords
biblio_threshold(M, what = "sources", min_papers = c(1, 5, 10, 50))   # sources with at least n papers
biblio_distribution(M, what = "authors")             # how many authors have 1, 2, 3 ... papers
biblio_dominance(M, what = "authors")                # Gini, Herfindahl-Hirschman, top shares
biblio_dominance(M, what = "sources", boot = 200, cores = 8)          # with bootstrap intervals
biblio_trend(M)                                      # annual production
biblio_trend(M, what = "keywords", n = 8)            # the top keywords by year, with rank and citations
biblio_growth(M)                                     # growth rate and doubling time, with intervals
biblio_collaboration(M)                              # collaboration indicators, in all and by year
biblio_lotka(M)                                      # Lotka's law, regression and maximum likelihood
biblio_bradford(M)                                   # Bradford's zones: the core sources
biblio_hindex(M, what = "authors")                   # h-, g- and m-index
biblio_dominance_factor(M, n = 10)                   # first-author dominance
biblio_cited(M, n = 20)                              # the most cited papers
biblio_countries(M, n = 20)                          # single- and multiple-country papers
```

| Verb | One row per | Main columns |
|----|----|----|
| [`biblio_describe()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_describe.md) | figure | `measure`, `value`, `percent` |
| [`biblio_top()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_top.md) | entry | `rank`, `name`, `papers`, `percent_papers`, `percent_total`, `cumulative_percent` |
| [`biblio_threshold()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_threshold.md) | threshold | `min_papers`, `entries`, `percent_entries`, `papers`, `percent_total` |
| [`biblio_distribution()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_distribution.md) | value | `value`, `count`, `percent`, `cumulative_percent`; second table `"summary"` |
| [`biblio_dominance()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_dominance.md) | measure | `measure`, `value`, `conf_low`, `conf_high` |
| [`biblio_trend()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_trend.md) | year and entry | `year`, `name`, `papers`, `percent`, `rank`, `citations_per_paper` |
| [`biblio_growth()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_growth.md) | measure | `measure`, `value`, `conf_low`, `conf_high`; second table `"fitted"` |
| [`biblio_collaboration()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_collaboration.md) | period | `period`, `papers`, `degree_of_collaboration`, `collaboration_coefficient` |
| [`biblio_lotka()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_lotka.md) | number of papers | `papers_written`, `authors`, `proportion`, `theoretical`, `fitted`; second table `"fit"` |
| [`biblio_bradford()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_bradford.md) | source | `source`, `rank`, `papers`, `cumulative_papers`, `zone`; second tables `"zones"`, `"fit"` |
| [`biblio_hindex()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_hindex.md) | author or source | `name`, `h_index`, `g_index`, `m_index`, `citations`, `papers` |
| [`biblio_dominance_factor()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_dominance_factor.md) | author | `author`, `dominance_factor`, `papers`, `first_authored` |
| [`biblio_cited()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_cited.md) | paper | `paper`, `doi`, `citations`, `citations_per_year`, `normalized_citations` |
| [`biblio_countries()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_countries.md) | country | `country`, `papers`, `share`, `scp`, `mcp`, `mcp_ratio`, `citations` |

Every result prints, plots
([`plot()`](https://rdrr.io/r/graphics/plot.default.html)) and gives a
plain data frame
([`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html); a
second table with `as.data.frame(x, what = "fit")`).
`what = "countries"` and
[`biblio_countries()`](https://pak.dynasite.org/Saqrmisc/reference/biblio_countries.md)
need `AU1_CO` and `AU_CO`, which `bibliometrix::metaTagExtraction()`
adds.

## AI Interpretation

### `pass()`

Pipe any R output to an AI model for scientific interpretation.

``` r

pass(result, action = "interpret", style = "scientific", output = "text",
     provider = "openai", model = NULL, context = NULL,
     system_message = NULL, prompt = NULL, base_url = NULL)
```

| Parameter | Options | Default |
|----|----|----|
| `action` | `"interpret"`, `"explain"`, `"write"`, `"summarize"`, `"critique"`, `"suggest"` | `"interpret"` |
| `style` | `"scientific"`, `"simple"`, `"detailed"`, `"brief"` | `"scientific"` |
| `output` | `"text"`, `"markdown"`, `"latex"`, `"html"` | `"text"` |
| `provider` | `"openai"`, `"anthropic"`, `"gemini"`, `"openrouter"`, or use `base_url` for local | `"openai"` |

``` r

t.test(mpg ~ am, data = mtcars) |> pass()
lm(mpg ~ wt + hp, data = mtcars) |> summary() |> pass(action = "write")
```

#### API Key Setup

``` r

set_openai_key("sk-...")
set_claude_key("sk-ant-...")
set_gemini_key("AIza...")
set_openrouter_key("sk-or-...")

# Or via environment variables in .Renviron:
# OPENAI_API_KEY=your-key
# ANTHROPIC_API_KEY=your-key
```

------------------------------------------------------------------------

## Output Formats

All table-producing functions share these parameters:

| Parameter | Options | Default |
|----|----|----|
| `format` | `"gt"`, `"plain"`, `"markdown"`, `"latex"`, `"kable"` | `"gt"` |
| `show_header` | `TRUE` / `FALSE` | `TRUE` |

Results can also be converted after the fact with
[`to_gt()`](https://pak.dynasite.org/Saqrmisc/reference/to_gt.md),
[`to_markdown()`](https://pak.dynasite.org/Saqrmisc/reference/to_markdown.md),
[`to_latex()`](https://pak.dynasite.org/Saqrmisc/reference/to_latex.md),
[`to_html()`](https://pak.dynasite.org/Saqrmisc/reference/to_html.md),
[`to_kable()`](https://pak.dynasite.org/Saqrmisc/reference/to_kable.md),
and
[`to_dataframe()`](https://pak.dynasite.org/Saqrmisc/reference/to_dataframe.md).

------------------------------------------------------------------------

## Vectorized Functions

For use in
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
and [`across()`](https://dplyr.tidyverse.org/reference/across.html)
workflows:

| Function                           | Description          |
|------------------------------------|----------------------|
| `center_vec(x)`                    | Mean-center a vector |
| `standardize_vec(x)`               | Z-score standardize  |
| `scale_vec(x, method, range)`      | Scale by SD or range |
| `reverse_code_vec(x, min, max)`    | Reverse code         |
| `winsorize_vec(x, probs)`          | Cap extreme values   |
| `is_outlier(x, method, threshold)` | Logical outlier flag |

These respect
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
for group-wise operations.

------------------------------------------------------------------------

## Citation

    Saqr, M. (2025). Saqrmisc: Comprehensive Data Analysis and Visualization Tools for R.
    GitHub: https://github.com/mohsaqr/Saqrmisc

## License

MIT License - see [LICENSE](https://pak.dynasite.org/Saqrmisc/LICENSE)
for details.

## Author

**Mohammed Saqr** - <saqr@saqr.me> -
[@mohsaqr](https://github.com/mohsaqr)
