# Descriptive bibliometrics on a bibliometrix data frame. The counts follow
# bibliometrix's own rules (biblioAnalysis(), summary(), tableTag(),
# dominance()), so every number it reports is reproduced; the verbs add
# percentages, thresholds, concentration and trends on the same counts, and
# stay fast on corpora of millions of papers.

# ---- fields --------------------------------------------------------------------

# What can be counted, the column it lives in, and how bibliometrix reads it.
.bb_fields <- c(sources = "SO", authors = "AU", institutions = "AU_UN", countries = "AU1_CO",
                keywords = "DE", keywords_plus = "ID", document_types = "DT")
.bb_rules <- c(sources = "source", authors = "author", institutions = "affiliation", countries = "tag",
               keywords = "tag", keywords_plus = "tag", document_types = "plain")
.bb_palette <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7", "#56B4E9", "#F0E442", "#999999",
                 "#000000")

.bb_check <- function(data) {
  if (!(is.data.frame(data) && nrow(data) >= 1L)) {
    .bad_input("`data` must be a data frame with one row per paper, such as a bibliometrix data frame")
  }
  invisible(data)
}

# The papers published from span[1] to span[2]; all of them without a span.
.bb_span <- function(data, span, year = "PY") {
  if (is.null(span)) return(data)
  # c(NA, NA) is logical, not numeric: an end left open twice is still a span.
  ok <- (is.numeric(span) || all(is.na(span))) && length(span) == 2L && !any(is.nan(span)) &&
    (anyNA(span) || span[1L] <= span[2L])
  if (!ok) {
    .bad_input("`span` must be two years, the first and the last, such as c(1980, 2025); NA leaves an end open")
  }
  column <- if (is.null(year)) "PY" else year
  .bb_one_string(column, "year")
  .bb_needs(data, column)
  years <- .bb_number(data[[column]])
  from <- if (is.na(span[1L])) -Inf else span[1L]
  to <- if (is.na(span[2L])) Inf else span[2L]
  inside <- !is.na(years) & years >= from & years <= to
  if (!any(inside)) .bad_input(sprintf("no paper has a year from %s to %s", format(from), format(to)))
  data[inside, , drop = FALSE]
}

# `one()` on the papers of each period of `every` years, the tables stacked
# under a first column `period`. Periods start at multiples of `every`
# (1980-1989 for 10), so they are the same whatever years the data holds.
.bb_every <- function(data, every, one, year = "PY") {
  .bb_whole(every, "every")
  if (!is.finite(every)) .bad_input("`every` must be a number of years, such as 10")
  .bb_needs(data, year)
  years <- .bb_number(data[[year]])
  dated <- !is.na(years)
  if (!any(dated)) .bad_input(sprintf("`%s` holds no year", year))
  start <- floor(years / every) * every
  starts <- sort(unique(start[dated]))
  label <- if (every == 1) format(starts) else sprintf("%d-%d", starts, starts + every - 1)
  # The rows of each period, found in one pass over the papers.
  members <- split(which(dated), factor(start[dated], levels = starts))
  pieces <- lapply(members, \(rows) one(data[rows, , drop = FALSE]))
  # A period without rows still adds its (empty) table, so the columns are never lost.
  stacked <- \(tables) {
    do.call(rbind, unname(Map(\(table, period) {
      data.frame(period = rep(period, nrow(table)), table, check.names = FALSE, stringsAsFactors = FALSE)
    }, tables, label)))
  }
  about <- attr(pieces[[1L]], "biblio")
  seconds <- lapply(stats::setNames(nm = names(about$tables)), \(name) {
    stacked(lapply(pieces, \(piece) attr(piece, "biblio")$tables[[name]]))
  })
  curves <- if (!is.null(about$curve)) stacked(lapply(pieces, \(piece) attr(piece, "biblio")$curve))
  extra <- about[setdiff(names(about), c("kind", "what", "title", "tables", "curve", "fitted"))]
  .bb_result(stacked(lapply(pieces, as.data.frame)), about$kind, about$what,
             sprintf("%s, by period of %s: %s to %s", sub(":.*$", "", about$title),
                     if (every == 1) "1 year" else sprintf("%d years", every), label[1L], label[length(label)]),
             extra = c(extra, list(tables = if (length(seconds) > 0L) seconds, curve = curves)))
}

# A column of years or citations as numbers. A factor is read by its labels:
# as.numeric() on a factor gives the level codes, not the years.
.bb_number <- function(values) {
  if (is.factor(values)) values <- as.character(values)
  as.numeric(values)
}

.bb_one_string <- function(value, argument) {
  if (!(is.character(value) && length(value) == 1L && !is.na(value) && nzchar(value))) {
    .bad_input(sprintf("`%s` must be one non-empty string", argument))
  }
  invisible(value)
}

.bb_whole <- function(value, argument, least = 1) {
  ok <- is.numeric(value) && length(value) == 1L && !is.na(value) && value >= least &&
    (is.infinite(value) || isTRUE(all.equal(value, round(value))))
  if (!ok) .bad_input(sprintf("`%s` must be one whole number, %s or more", argument, format(least)))
  invisible(value)
}

.bb_column <- function(data, what, column) {
  chosen <- if (is.null(column)) .bb_fields[[what]] else column
  .bb_one_string(chosen, "column")
  if (!chosen %in% names(data)) {
    hint <- if (chosen %in% c("AU_CO", "AU1_CO")) {
      sprintf("; bibliometrix::metaTagExtraction(M, Field = \"%s\") adds it", chosen)
    } else {
      ""
    }
    .bad_input(sprintf("`data` has no column `%s`%s", chosen, hint))
  }
  chosen
}

.bb_needs <- function(data, columns) {
  absent <- setdiff(columns, names(data))
  if (length(absent) > 0L) {
    hint <- if (any(absent %in% c("AU_CO", "AU1_CO", "SR"))) {
      "; bibliometrix::metaTagExtraction() adds AU_CO, AU1_CO and SR"
    } else {
      ""
    }
    .bad_input(sprintf("`data` has no column(s) %s%s", paste(absent, collapse = ", "), hint))
  }
  invisible(data)
}

# ---- tokens --------------------------------------------------------------------

# The terms of one field as bibliometrix reads them: `row` (the paper's row in
# `data`) and `term`, one element per appearance, missing terms dropped.
# Each rule is the code path bibliometrix takes for that field:
#   author       biblioAnalysis(): split on `sep`, both ends trimmed
#   source       biblioAnalysis(): commas deleted, one term per paper
#   affiliation  biblioAnalysis(): fixed split, leading space trimmed, a paper
#                with an empty field counted under "NA"
#   tag          tableTag(): papers with a repeated SR dropped, white space,
#                full stops and commas made one space, empty terms dropped
#   plain        table(): the value as it is
.bb_tokens <- function(data, what, column = NULL, sep = ";") {
  field <- .bb_column(data, what, column)
  rule <- if (is.null(column)) .bb_rules[[what]] else "tag"
  values <- as.character(data[[field]])
  rows <- seq_len(nrow(data))
  if (rule %in% c("source", "plain")) {
    term <- if (rule == "source") gsub(",", "", values, fixed = TRUE) else values
    keep <- !is.na(term)
    return(list(row = rows[keep], term = term[keep], per_paper = NULL, frame = rows))
  }
  if (rule == "tag" && "SR" %in% names(data)) {
    once <- !duplicated(data$SR)
    values <- values[once]
    rows <- rows[once]
  }
  parts <- if (rule == "affiliation") strsplit(values, sep, fixed = TRUE) else strsplit(values, sep)
  if (rule == "affiliation") parts[lengths(parts) == 0L] <- "NA"
  per_paper <- lengths(parts)
  row <- rep.int(rows, per_paper)
  term <- unlist(parts, use.names = FALSE)
  if (is.null(term)) term <- character()
  term <- switch(rule,
                 author = .bb_trim(term, "(^[[:space:]]+|[[:space:]]+$)", global = TRUE),
                 affiliation = .bb_trim(term, "^\\s+", global = FALSE),
                 tag = trimws(.bb_squash(term)))
  keep <- !is.na(term)
  if (rule == "tag") keep <- keep & nzchar(term)
  # Each appearance's part of its paper, shared equally among the paper's authors.
  share <- if (rule == "author") rep.int(1 / per_paper, per_paper)[keep]
  # `frame`: the papers counted, without the repeated records a tag rule drops.
  list(row = row[keep], term = term[keep], per_paper = per_paper, first = .bb_first(parts, rule), share = share,
       frame = rows)
}

# Trimming only the terms that carry white space: same result, far fewer
# regular-expression calls on a large corpus.
.bb_trim <- function(term, pattern, global) {
  spaced <- !is.na(term) & grepl("^[[:space:]]|[[:space:]]$", term)
  term[spaced] <- if (global) gsub(pattern, "", term[spaced]) else sub(pattern, "", term[spaced])
  term
}

.bb_squash <- function(term) {
  marked <- !is.na(term) & grepl("[[:space:].,]", term)
  term[marked] <- gsub("\\s+|\\.|\\,", " ", term[marked])
  term
}

# Each paper's first author, trimmed; NA for a paper with none.
.bb_first <- function(parts, rule) {
  if (rule != "author") return(NULL)
  has <- lengths(parts) > 0L
  first <- rep(NA_character_, length(parts))
  first[has] <- vapply(parts[has], `[[`, character(1), 1L)
  .bb_trim(first, "(^[[:space:]]+|[[:space:]]+$)", global = TRUE)
}

# The sum of `x` in each of `bins` groups numbered by `code`; 0 for a group without members.
.bb_sum_by <- function(x, code, bins) {
  sums <- numeric(bins)
  if (length(x) == 0L) return(sums)
  grouped <- rowsum(x, code, reorder = TRUE)
  sums[as.integer(rownames(grouped))] <- grouped[, 1L]
  sums
}

# Kolmogorov-Smirnov comparison of two vectors, as bibliometrix runs it. Its
# one expected warning, that ties make the p-value approximate, is not passed on.
.bb_ks <- function(observed, expected) {
  withCallingHandlers(
    stats::ks.test(observed, expected, exact = FALSE),
    warning = \(w) if (grepl("ties", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
  )
}

# Terms counted as sort(table(term), decreasing = TRUE) counts them: one row
# per distinct term, most appearances first, ties in the order of sort().
.bb_count <- function(term) {
  levels <- sort(unique(term))
  code <- match(term, levels)
  papers <- tabulate(code, nbins = length(levels))
  by_count <- order(-papers, method = "radix")
  list(name = levels[by_count], papers = papers[by_count], code = match(code, by_count))
}

.bb_table <- function(data, what, column, sep) {
  tokens <- .bb_tokens(data, what, column, sep)
  counted <- .bb_count(tokens$term)
  c(tokens, counted)
}

# ---- result object -------------------------------------------------------------

.bb_result <- function(table, kind, what, title, extra = list()) {
  rownames(table) <- NULL
  attr(table, "biblio") <- c(list(kind = kind, what = what, title = title), extra)
  class(table) <- c("saqr_biblio", "data.frame")
  table
}

.bb_label <- function(what, column) if (is.null(column)) gsub("_", " ", what, fixed = TRUE) else column

#' Methods for descriptive bibliometric results
#'
#' Every `biblio_*()` verb returns a `saqr_biblio` object: a data frame with
#' one row per observation and a title. `as.data.frame()` gives the plain data
#' frame, `print()` shows the first rows, `summary()` describes the table and
#' `plot()` draws it.
#'
#' @param x,object A `saqr_biblio` object.
#' @param n Rows to print. Default 20.
#' @param what A second table of the result, by name: `"fit"` and `"zones"`
#'   for [biblio_bradford()], `"fit"` for [biblio_lotka()], `"fit"` and
#'   `"fitted"` for [biblio_growth()]. Default `NULL`, the main table.
#' @param row.names,optional Unused; present for the generic.
#' @param ... Unused.
#'
#' @return `as.data.frame()`: a base data frame, one row per observation, with
#'   the columns the verb documents. `print()`: `x`, invisibly. `summary()`: a
#'   one-row data frame with `result`, `what`, `rows`, `columns` and
#'   `tables` (the second tables, if any). `plot()`: a `ggplot` object.
#'
#' @examples
#' papers <- data.frame(
#'   AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
#'   SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
#'   PY = c(2020, 2020, 2021, 2022)
#' )
#' top <- biblio_top(papers, what = "authors")
#' as.data.frame(top)
#' summary(top)
#' plot(top)
#' @name saqr_biblio
NULL

#' @rdname saqr_biblio
#' @export
as.data.frame.saqr_biblio <- function(x, row.names = NULL, optional = FALSE, ..., what = NULL) {
  if (!is.null(what)) {
    tables <- attr(x, "biblio")$tables
    .bb_one_string(what, "what")
    if (!what %in% names(tables)) {
      .bad_input(sprintf("this result has no table \"%s\"; it has %s", what,
                         if (length(tables) > 0L) paste(sprintf("\"%s\"", names(tables)), collapse = ", ") else "only the main one"))
    }
    return(tables[[what]])
  }
  attr(x, "biblio") <- NULL
  class(x) <- "data.frame"
  x
}

#' @rdname saqr_biblio
#' @export
print.saqr_biblio <- function(x, n = 20, ...) {
  table <- as.data.frame(x)
  cat(attr(x, "biblio")$title, "\n", sep = "")
  if ("measure" %in% names(table)) {
    table <- .bb_shown(table)
    n <- max(n, nrow(table))
  }
  print(utils::head(table, n), row.names = FALSE, digits = 4)
  if (nrow(table) > n) {
    cat(sprintf("... %s more rows; as.data.frame() gives all\n", format(nrow(table) - n, big.mark = ",")))
  }
  tables <- attr(x, "biblio")$tables
  invisible(lapply(names(tables), \(name) {
    cat(sprintf("\n%s (as.data.frame(x, what = \"%s\")):\n", name, name))
    second <- tables[[name]]
    if ("measure" %in% names(second)) second <- .bb_shown(second)
    print(utils::head(second, n), row.names = FALSE, digits = 4)
  }))
  invisible(x)
}

# Years, counts and ratios share a column: each is shown at its own precision.
.bb_shown <- function(table) {
  shown <- \(v) ifelse(is.na(v), "", formatC(v, digits = 6, format = "fg", big.mark = ","))
  measured <- setdiff(names(table), c("measure", "percent"))
  table[measured] <- lapply(table[measured], shown)
  if ("percent" %in% names(table)) table$percent <- ifelse(is.na(table$percent), "", sprintf("%.1f", table$percent))
  table
}

#' @rdname saqr_biblio
#' @export
summary.saqr_biblio <- function(object, ...) {
  about <- attr(object, "biblio")
  data.frame(result = about$kind, what = about$what, rows = nrow(object),
             columns = paste(names(object), collapse = ", "),
             tables = paste(names(about$tables), collapse = ", "), stringsAsFactors = FALSE)
}

# ---- biblio_top ----------------------------------------------------------------

#' The most frequent sources, authors, institutions, countries or keywords
#'
#' @description
#' Counts one field of a bibliometrix data frame and returns the ranked
#' table, with each entry's share. The counts are those of
#' `bibliometrix::biblioAnalysis()` (`$Sources`, `$Authors`, `$AuthorsFrac`,
#' `$Affiliations`, `$Countries`, `$DE`, `$ID`, `$Documents`), read the same
#' way:
#'
#' * an entry is counted once per appearance;
#' * author and institution names are trimmed, commas are deleted from
#'   source titles, and in keywords and countries white space, full stops and
#'   commas become one space;
#' * keywords and countries are counted over papers with distinct `SR`
#'   (bibliometrix drops repeated records there); a data frame without `SR`
#'   is counted as it is;
#' * a paper with an empty `AU_UN` counts under the institution `"NA"`;
#' * ties keep the order of `sort()`.
#'
#' @param data A bibliometrix data frame, one row per paper.
#' @param what `"sources"` (`SO`, default), `"authors"` (`AU`),
#'   `"institutions"` (`AU_UN`), `"countries"` (`AU1_CO`, the corresponding
#'   author's country), `"keywords"` (`DE`), `"keywords_plus"` (`ID`) or
#'   `"document_types"` (`DT`).
#' @param n How many rows to return, from the top. Default 20; `Inf` for all.
#' @param column Another column to count instead, read as bibliometrix's
#'   `tableTag()` reads a field. Default `NULL`.
#' @param sep The separator inside a field. Default `";"`.
#' @param span The years to describe: the first and the last, such as
#'   `c(1980, 2025)`, both included; `NA` leaves an end open, as in
#'   `c(2000, NA)`. Papers outside it, and papers without a year, are left
#'   out before anything is counted, so the result is that of the same call
#'   on those papers alone. Default `NULL`: every paper.
#' @param every Describe each period of this many years on its own: `10` for
#'   decades (`1980-1989`, `1990-1999` ...), `5`, or `1` for single years.
#'   The result is the same table for each period, stacked under a first
#'   column `period`; papers without a year are left out. Default `NULL`:
#'   all years together.
#'
#' @return A `saqr_biblio` data frame, one row per entry: `rank` (ties share
#'   the lowest rank), `name`, `papers` (appearances), `percent_papers` (of
#'   all papers in `data`), `percent_total` (of all appearances) and
#'   `cumulative_percent` (of all appearances, down the table). For authors,
#'   also `papers_fractional` (each paper shared equally among its authors).
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` when `data` is not a data frame with rows, the
#' column is absent, or `n` is not a whole number of 1 or more.
#'
#' @references
#' Aria, M., & Cuccurullo, C. (2017). bibliometrix: An R-tool for
#' comprehensive science mapping analysis. *Journal of Informetrics*, 11(4),
#' 959-975. \doi{10.1016/j.joi.2017.08.007}
#'
#' @examples
#' papers <- data.frame(
#'   AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
#'   SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
#'   DE = c("CHATBOT; LEARNING", "CHATBOT", NA, "LEARNING; TUTORING")
#' )
#' biblio_top(papers)
#' biblio_top(papers, what = "authors")
#' biblio_top(papers, what = "keywords", n = 2)
#' @seealso [biblio_describe()], [biblio_threshold()], [biblio_dominance()],
#'   [biblio_trend()]
#' @export
biblio_top <- function(data,
                       what = c("sources", "authors", "institutions", "countries", "keywords", "keywords_plus",
                                "document_types"),
                       n = 20, column = NULL, sep = ";", span = NULL, every = NULL) {
  what <- match.arg(what)
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) return(.bb_every(data, every, \(piece) biblio_top(piece, what = what, n = n, column = column, sep = sep)))
  .bb_whole(n, "n")
  .bb_one_string(sep, "sep")
  .bb_build_top(.bb_table(data, what, column, sep), nrow(data), what, column, n)
}

.bb_build_top <- function(counted, n_papers, what, column, n) {
  total <- sum(counted$papers)
  table <- data.frame(rank = rank(-counted$papers, ties.method = "min"),
                      name = counted$name,
                      papers = counted$papers,
                      percent_papers = 100 * counted$papers / n_papers,
                      percent_total = 100 * counted$papers / total,
                      cumulative_percent = 100 * cumsum(counted$papers) / total,
                      stringsAsFactors = FALSE)
  if (what == "authors" && is.null(column)) {
    table$papers_fractional <- as.vector(rowsum(counted$share, counted$code, reorder = TRUE))
  }
  shown <- utils::head(table, n)
  .bb_result(shown, "top", what,
             sprintf("Top %s: %s of %s, %s appearances in %s papers", .bb_label(what, column),
                     format(nrow(shown), big.mark = ","), format(nrow(table), big.mark = ","),
                     format(total, big.mark = ","), format(n_papers, big.mark = ",")))
}

# ---- biblio_threshold ----------------------------------------------------------

#' How many sources, authors or keywords have at least n papers
#'
#' @description
#' For each threshold, counts the entries with that many papers or more, and
#' the share of all entries and of all appearances they hold: how many
#' journals published 10 papers or more, and what part of the corpus those
#' journals carry. Counted as [biblio_top()] counts.
#'
#' @inheritParams biblio_top
#' @param min_papers The thresholds: whole numbers of 1 or more. Default
#'   `c(1, 2, 5, 10, 20, 50, 100)`.
#'
#' @return A `saqr_biblio` data frame, one row per threshold: `min_papers`,
#'   `entries` (entries with at least that many papers), `percent_entries`
#'   (of all entries), `papers` (their appearances) and `percent_total` (of
#'   all appearances).
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data`, column or `min_papers`.
#'
#' @examples
#' papers <- data.frame(
#'   SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A", "JOURNAL C")
#' )
#' biblio_threshold(papers, min_papers = c(1, 2, 3))
#' @seealso [biblio_top()], [biblio_dominance()]
#' @export
biblio_threshold <- function(data,
                             what = c("sources", "authors", "institutions", "countries", "keywords",
                                      "keywords_plus", "document_types"),
                             min_papers = c(1, 2, 5, 10, 20, 50, 100), column = NULL, sep = ";", span = NULL,
                             every = NULL) {
  what <- match.arg(what)
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) return(.bb_every(data, every, \(piece) biblio_threshold(piece, what = what, min_papers = min_papers, column = column, sep = sep)))
  .bb_one_string(sep, "sep")
  .bb_check_thresholds(min_papers)
  .bb_build_threshold(.bb_table(data, what, column, sep), what, column, min_papers)
}

.bb_build_threshold <- function(counted, what, column, min_papers) {
  thresholds <- sort(unique(min_papers))
  ascending <- as.numeric(rev(counted$papers))
  below <- findInterval(thresholds - 0.5, ascending)
  held <- sum(ascending) - c(0, cumsum(ascending))[below + 1L]
  table <- data.frame(min_papers = thresholds,
                      entries = length(ascending) - below,
                      percent_entries = 100 * (length(ascending) - below) / length(ascending),
                      papers = held,
                      percent_total = 100 * held / sum(ascending))
  .bb_result(table, "threshold", what,
             sprintf("%s with at least n papers: %s entries, %s appearances", .bb_sentence(.bb_label(what, column)),
                     format(length(ascending), big.mark = ","), format(sum(ascending), big.mark = ",")))
}

.bb_sentence <- function(text) paste0(toupper(substr(text, 1L, 1L)), substr(text, 2L, nchar(text)))

# ---- biblio_dominance ----------------------------------------------------------

#' How concentrated the papers are among sources, authors or keywords
#'
#' @description
#' Measures how unevenly the appearances are spread over the entries of one
#' field, counted as [biblio_top()] counts:
#'
#' * `gini`: the Gini coefficient, 0 when every entry has the same number of
#'   papers, near 1 when a few hold nearly all;
#' * `hhi`: the Herfindahl-Hirschman index, the sum of squared shares;
#' * `effective_entries`: `1 / hhi`, the number of equal-sized entries that
#'   would be as concentrated;
#' * `top_<p>_percent_share`: the percentage of appearances held by the top
#'   `p` percent of entries (at least one entry);
#' * `entries_for_half`: the fewest entries that hold half the appearances,
#'   and `percent_entries_for_half`, those as a percentage of all entries.
#'
#' With `boot` above 0, papers are resampled with replacement that many
#' times and `hhi`, `effective_entries` and `entries_for_half` get a
#' percentile interval. The other measures count the entries, and a resample
#' loses the entries with few papers, so its values are biased and no
#' interval is given for them. A corpus that is the whole population needs
#' no interval, so the default is none.
#'
#' @inheritParams biblio_top
#' @param top The top shares to report, as proportions of entries. Default
#'   `c(0.01, 0.05, 0.10)`.
#' @param boot Bootstrap draws for the intervals. Default 0, no intervals.
#' @param conf_level Level of the intervals. Default 0.95.
#' @param cores Processes to run the draws on. Default 1. The result does not
#'   depend on it. Windows runs on one.
#' @param seed A whole number to make the draws repeatable. Default `NULL`.
#'
#' @return A `saqr_biblio` data frame, one row per measure: `measure`,
#'   `value`, `conf_low` and `conf_high` (`NA` without `boot`, and for the
#'   measures that get no interval).
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data`, column, `top`, `boot`,
#' `conf_level`, `cores` or `seed`. Warns `saqrmisc_serial` when `cores` is
#' above 1 on Windows.
#'
#' @references
#' Gini, C. (1912). *Variabilita e mutabilita*. Tipografia di Paolo Cuppini.
#'
#' Hirschman, A. O. (1964). The paternity of an index. *The American
#' Economic Review*, 54(5), 761-762.
#'
#' Lorenz, M. O. (1905). Methods of measuring the concentration of wealth.
#' *Publications of the American Statistical Association*, 9(70), 209-219.
#' \doi{10.2307/2276207}
#'
#' @examples
#' papers <- data.frame(
#'   SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A", "JOURNAL C")
#' )
#' biblio_dominance(papers)
#' biblio_dominance(papers, boot = 50, seed = 1)
#' @seealso [biblio_top()], [biblio_threshold()], [biblio_dominance_factor()]
#' @export
biblio_dominance <- function(data,
                             what = c("sources", "authors", "institutions", "countries", "keywords",
                                      "keywords_plus", "document_types"),
                             top = c(0.01, 0.05, 0.10), boot = 0, conf_level = 0.95, cores = 1, seed = NULL,
                             column = NULL, sep = ";", span = NULL, every = NULL) {
  what <- match.arg(what)
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) return(.bb_every(data, every, \(piece) biblio_dominance(piece, what = what, top = top, boot = boot, conf_level = conf_level, cores = cores,
                                                                              seed = seed, column = column, sep = sep)))
  .bb_one_string(sep, "sep")
  .bb_check_top(top)
  .bb_whole(boot, "boot", least = 0)
  .bb_whole(cores, "cores")
  if (!(is.numeric(conf_level) && length(conf_level) == 1L && !is.na(conf_level) && conf_level > 0 && conf_level < 1)) {
    .bad_input("`conf_level` must be one number between 0 and 1")
  }
  if (!is.null(seed)) .bb_whole(seed, "seed", least = 0)
  .bb_build_dominance(.bb_table(data, what, column, sep), nrow(data), what, column, top, boot, conf_level, cores, seed)
}

.bb_build_dominance <- function(counted, n_papers, what, column, top, boot = 0, conf_level = 0.95, cores = 1,
                                seed = NULL) {
  top <- sort(unique(top))
  value <- .bb_concentration(counted$papers, top)
  table <- data.frame(measure = names(value), value = unname(value), conf_low = NA_real_, conf_high = NA_real_,
                      stringsAsFactors = FALSE)
  if (boot > 0) {
    # The papers resampled are the papers counted: a repeated record is not a second paper.
    population <- length(counted$frame)
    at <- match(counted$row, counted$frame)
    one <- \() {
      weight <- tabulate(sample.int(population, population, replace = TRUE), nbins = population)
      drawn <- .bb_sum_by(weight[at], counted$code, length(counted$papers))
      .bb_concentration(drawn[drawn > 0], top)
    }
    draws <- do.call(rbind, .bb_boot(boot, one, cores, seed))
    # A draw of papers that name no entry has no concentration to measure.
    defined <- stats::complete.cases(draws)
    if (!all(defined)) {
      warning(warningCondition(sprintf("%d of %d bootstrap draws held no entry and are left out of the intervals",
                                       sum(!defined), boot), class = "saqrmisc_boot_undefined", call = NULL))
    }
    draws <- draws[defined, , drop = FALSE]
    tail <- (1 - conf_level) / 2
    # Only the measures that do not count the entries: a resample loses the
    # entries with few papers, so the others come out biased.
    resampled <- table$measure %in% c("hhi", "effective_entries", "entries_for_half")
    if (nrow(draws) > 0L) {
      table$conf_low[resampled] <- apply(draws[, resampled, drop = FALSE], 2L, stats::quantile, probs = tail,
                                         names = FALSE)
      table$conf_high[resampled] <- apply(draws[, resampled, drop = FALSE], 2L, stats::quantile, probs = 1 - tail,
                                          names = FALSE)
    }
  }
  .bb_result(table, "dominance", what,
             sprintf("Concentration of %s: %s entries, %s appearances%s", .bb_label(what, column),
                     format(length(counted$papers), big.mark = ","), format(sum(counted$papers), big.mark = ","),
                     if (boot > 0) sprintf("; %g%% intervals from %d draws", 100 * conf_level, boot) else ""),
             extra = list(curve = .bb_lorenz(counted$papers)))
}

# The concentration measures of a vector of counts.
.bb_concentration <- function(papers, top) {
  # As doubles: entries * papers passes the integer range on a large corpus.
  descending <- as.numeric(sort(papers, decreasing = TRUE))
  entries <- length(descending)
  measures <- c("entries", "papers", "gini", "hhi", "effective_entries",
                sprintf("top_%s_percent_share", format(100 * top, trim = TRUE)),
                "entries_for_half", "percent_entries_for_half")
  # Without an entry there is nothing to be concentrated: only the two counts are defined.
  if (entries == 0L) {
    return(stats::setNames(c(0, 0, rep(NA_real_, length(measures) - 2L)), measures))
  }
  total <- sum(descending)
  share <- descending / total
  position <- seq_len(entries)
  # Gini from the ordered counts: sum((2i - n - 1) x_i) / (n sum(x)), x ascending.
  gini <- sum((entries + 1 - 2 * position) * descending) / (entries * total)
  hhi <- sum(share^2)
  held <- cumsum(descending)
  top_count <- pmax(1, ceiling(top * entries))
  for_half <- which(held >= total / 2)[1L]
  values <- c(entries, total, gini, hhi, 1 / hhi, 100 * held[top_count] / total, for_half, 100 * for_half / entries)
  stats::setNames(values, measures)
}

# The Lorenz curve of the counts, at 200 points at most.
.bb_lorenz <- function(papers) {
  ascending <- as.numeric(sort(papers))
  at <- unique(round(seq(1, length(ascending), length.out = min(length(ascending), 200L))))
  data.frame(entries_share = c(0, 100 * at / length(ascending)),
             papers_share = c(0, 100 * cumsum(ascending)[at] / sum(ascending)))
}

# `one()` run `reps` times, each on its own L'Ecuyer stream, so the draws are
# the same on one process or several. The caller's generator is put back.
.bb_boot <- function(reps, one, cores, seed) {
  if (is.null(seed)) seed <- sample.int(.Machine$integer.max, 1L)
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_kind <- RNGkind()
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) assign(".Random.seed", old_seed, envir = globalenv()) else rm(".Random.seed", envir = globalenv())
  }, add = TRUE, after = FALSE)
  set.seed(seed, kind = "L'Ecuyer-CMRG")
  first <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  streams <- Reduce(\(stream, i) parallel::nextRNGStream(stream), seq_len(reps - 1L), first, accumulate = TRUE)
  run <- \(stream) {
    assign(".Random.seed", stream, envir = globalenv())
    one()
  }
  if (cores > 1 && identical(.Platform$OS.type, "windows")) {
    warning(warningCondition("`cores` above 1 is not available on Windows; the draws run on one process",
                             class = "saqrmisc_serial", call = NULL))
    cores <- 1
  }
  if (cores == 1) return(lapply(streams, run))
  draws <- parallel::mclapply(streams, run, mc.cores = cores, mc.set.seed = FALSE)
  .bb_delivered(draws)
  failed <- vapply(draws, inherits, logical(1), what = "try-error")
  if (any(failed)) {
    stop(errorCondition(sprintf("%d of %d bootstrap draws failed: %s", sum(failed), reps,
                                conditionMessage(attr(draws[[which(failed)[1L]]], "condition"))),
                        class = "saqrmisc_boot_failed", call = NULL))
  }
  draws
}

# ---- biblio_dominance_factor ---------------------------------------------------

#' Authors' dominance factor
#'
#' @description
#' For each author who is first author of a multi-authored paper, the
#' dominance factor of Kumar and Kumar (2008): the multi-authored papers the
#' author leads, over all the author's multi-authored papers. The table is
#' that of `bibliometrix::dominance()`: the `n` such authors with most
#' papers, ordered by dominance factor.
#'
#' @inheritParams biblio_top
#' @param n How many authors, taken by number of papers. Default 10.
#'
#' @return A `saqr_biblio` data frame, one row per author: `author`,
#'   `dominance_factor`, `papers`, `single_authored`, `multi_authored`,
#'   `first_authored` (multi-authored papers as first author),
#'   `rank_papers` and `rank_dominance`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data`, a missing `AU` or a bad `n`.
#' Unlike bibliometrix, a paper without authors does not turn the
#' single-authored counts into `NA`, and asking for more authors than there
#' are returns those there are.
#'
#' @references
#' Kumar, S., & Kumar, S. (2008). Collaboration in research productivity in
#' oil seed research institutes of India. In *Proceedings of the Fourth
#' International Conference on Webometrics, Informetrics and Scientometrics*.
#'
#' @examples
#' papers <- data.frame(AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"))
#' biblio_dominance_factor(papers)
#' @seealso [biblio_top()], [biblio_dominance()]
#' @export
biblio_dominance_factor <- function(data, n = 10, sep = ";", span = NULL, every = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) return(.bb_every(data, every, \(piece) biblio_dominance_factor(piece, n = n, sep = sep)))
  .bb_whole(n, "n")
  .bb_one_string(sep, "sep")
  counted <- .bb_table(data, "authors", NULL, sep)
  multi <- counted$per_paper > 1L
  first <- counted$first
  leads <- .bb_count(first[multi & !is.na(first)])
  author <- sort(leads$name)
  first_authored <- leads$papers[match(author, leads$name)]
  single <- tabulate(match(first[!multi & !is.na(first)], author), nbins = length(author))
  papers <- counted$papers[match(author, counted$name)]
  table <- data.frame(author = author, dominance_factor = first_authored / (papers - single), papers = papers,
                      single_authored = single, multi_authored = papers - single, first_authored = first_authored,
                      stringsAsFactors = FALSE)
  table <- utils::head(table[order(-table$papers, method = "radix"), ], n)
  table$rank_papers <- rank(-table$papers, ties.method = "min")
  table <- table[order(-table$dominance_factor, method = "radix"), ]
  table$rank_dominance <- rank(-table$dominance_factor, ties.method = "min")
  .bb_result(table, "dominance_factor", "authors",
             sprintf("Dominance factor of the %d first authors with most papers", nrow(table)))
}

# ---- biblio_trend --------------------------------------------------------------

#' Papers per year, in all or for the most frequent entries
#'
#' @description
#' `what = "documents"` gives the annual production, as bibliometrix's
#' `summary()` reports it. Any other `what` gives, for its `n` most frequent
#' entries (as [biblio_top()] ranks them), their appearances in each year
#' and the share of that year's papers.
#'
#' @inheritParams biblio_top
#' @param what `"documents"` (default) or a field of [biblio_top()].
#' @param n How many entries to follow. Default 10. Not used for
#'   `"documents"`.
#' @param year The publication-year column. Default `"PY"`.
#'
#' @return A `saqr_biblio` data frame, one row per year and entry, every year
#'   from the first to the last for each entry: `year`, `name`
#'   (`"documents"` for the annual production), `papers`, `percent` (of
#'   all papers with a year for `"documents"`, of that year's papers
#'   otherwise), `rank` (the entry's place among the followed entries in
#'   that year, `NA` without papers) and `citations_per_paper` (mean
#'   citations of those papers; `NA` without `TC`).
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data`, column, `n` or `year`
#' column. A message counts the papers without a year, which are left out.
#'
#' @examples
#' papers <- data.frame(
#'   SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
#'   PY = c(2020, 2020, 2021, 2022)
#' )
#' biblio_trend(papers)
#' biblio_trend(papers, what = "sources", n = 2)
#' @seealso [biblio_top()], [biblio_describe()]
#' @export
biblio_trend <- function(data,
                         what = c("documents", "sources", "authors", "institutions", "countries", "keywords",
                                  "keywords_plus", "document_types"),
                         n = 10, year = "PY", column = NULL, sep = ";", span = NULL) {
  what <- match.arg(what)
  .bb_check(data)
  data <- .bb_span(data, span, year)
  .bb_whole(n, "n")
  .bb_one_string(sep, "sep")
  .bb_needs(data, year)
  years <- .bb_number(data[[year]])
  if (all(is.na(years))) .bad_input(sprintf("`%s` holds no year", year))
  if (anyNA(years)) message(sprintf("biblio_trend: %d papers without a year are left out", sum(is.na(years))))
  counted <- if (what == "documents") NULL else .bb_table(data, what, column, sep)
  .bb_build_trend(counted, years, what, column, n, if ("TC" %in% names(data)) .bb_number(data$TC))
}

.bb_build_trend <- function(counted, years, what, column, n, citations = NULL) {
  dated <- !is.na(years)
  # One row per entry and year: sized before anything is made, and as doubles,
  # since the product passes the integer range.
  followed <- if (what == "documents") 1 else min(n, length(counted$name))
  rows <- followed * (max(years[dated]) - min(years[dated]) + 1)
  if (rows > 2e7) {
    .bad_input(sprintf("%s entries over %s years would give %s rows; lower `n` or narrow `span`",
                       format(followed, big.mark = ","),
                       format(max(years[dated]) - min(years[dated]) + 1, big.mark = ","),
                       format(rows, big.mark = ",")))
  }
  span <- seq(min(years[dated]), max(years[dated]))
  per_year <- tabulate(match(years[dated], span), nbins = length(span))
  if (what == "documents") {
    cited <- if (is.null(citations)) rep(NA_real_, length(span)) else {
      .bb_sum_by(citations[dated], match(years[dated], span), length(span)) / per_year
    }
    table <- data.frame(year = span, name = "documents", papers = per_year,
                        percent = 100 * per_year / sum(per_year), rank = 1L, citations_per_paper = cited,
                        stringsAsFactors = FALSE)
    table <- table[table$papers > 0, ]
    return(.bb_result(table, "trend", what,
                      sprintf("Annual production: %s papers, %d to %d", format(sum(per_year), big.mark = ","),
                              min(span), max(span))))
  }
  kept <- counted$code <= followed & dated[counted$row]
  cell <- (counted$code[kept] - 1L) * length(span) + match(years[counted$row[kept]], span)
  papers <- tabulate(cell, nbins = followed * length(span))
  table <- data.frame(year = rep(span, times = followed),
                      name = rep(counted$name[seq_len(followed)], each = length(span)),
                      papers = papers,
                      percent = 100 * papers / rep(per_year, times = followed),
                      stringsAsFactors = FALSE)
  table$percent[is.nan(table$percent)] <- 0
  # The place among the followed entries in that year; none for a year without papers.
  table$rank <- as.integer(stats::ave(-table$papers, table$year, FUN = \(v) rank(v, ties.method = "min")))
  table$rank[table$papers == 0L] <- NA_integer_
  table$citations_per_paper <- if (is.null(citations)) NA_real_ else {
    .bb_sum_by(citations[counted$row[kept]], cell, followed * length(span)) / papers
  }
  table$citations_per_paper[table$papers == 0L] <- NA_real_
  .bb_result(table, "trend", what,
             sprintf("The %d most frequent %s by year, %d to %d", followed, .bb_label(what, column),
                     min(span), max(span)))
}

# ---- biblio_cited --------------------------------------------------------------

#' The most cited papers
#'
#' @description
#' The papers ordered by citations, with citations per year and citations
#' normalised by the mean of the paper's year: the table
#' `bibliometrix::biblioAnalysis()` returns as `$MostCitedPapers`.
#'
#' @inheritParams biblio_top
#' @param n How many papers. Default 20; `Inf` for all.
#' @param current_year The year citations per year are counted to. Default:
#'   this year, as bibliometrix does.
#'
#' @return A `saqr_biblio` data frame, one row per paper: `paper` (`SR`),
#'   `doi`, `citations`, `citations_per_year`
#'   (`citations / (current_year - PY + 1)`) and `normalized_citations`
#'   (`citations` over the mean citations of the papers of the same year).
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data` or `n`, or when `SR`, `TC`
#' or `PY` is absent.
#'
#' @examples
#' papers <- data.frame(
#'   SR = c("KIM J, 2020, J A", "LEE A, 2020, J A", "CHO M, 2021, J B"),
#'   DI = c("10.1/a", NA, "10.1/c"),
#'   TC = c(30, 10, 4),
#'   PY = c(2020, 2020, 2021)
#' )
#' biblio_cited(papers, current_year = 2026)
#' @seealso [biblio_top()], [biblio_describe()]
#' @export
biblio_cited <- function(data, n = 20, current_year = as.numeric(format(Sys.Date(), "%Y")), span = NULL,
                         every = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) return(.bb_every(data, every, \(piece) biblio_cited(piece, n = n, current_year = current_year)))
  .bb_whole(n, "n")
  .bb_whole(current_year, "current_year")
  .bb_needs(data, c("SR", "TC", "PY"))
  citations <- .bb_number(data$TC)
  years <- .bb_number(data$PY)
  # A paper without a year is compared with the other papers without one.
  year_mean <- stats::ave(citations, match(years, unique(years)), FUN = mean)
  table <- data.frame(paper = as.character(data$SR),
                      doi = if ("DI" %in% names(data)) as.character(data$DI) else "",
                      citations = citations,
                      citations_per_year = citations / (current_year - years + 1),
                      normalized_citations = citations / year_mean,
                      stringsAsFactors = FALSE)
  table <- utils::head(table[order(-table$citations, method = "radix"), ], n)
  .bb_result(table, "cited", "papers",
             sprintf("Most cited papers: %s of %s", format(nrow(table), big.mark = ","),
                     format(nrow(data), big.mark = ",")))
}

# ---- biblio_countries ----------------------------------------------------------

#' Corresponding authors' countries, with single- and multiple-country papers
#'
#' @description
#' The countries of the corresponding authors, each with its single-country
#' (`scp`) and multiple-country (`mcp`) papers and its citations: the tables
#' bibliometrix's `summary()` returns as `$MostProdCountries` and
#' `$TCperCountries`, in one.
#'
#' The two columns are split on `;`, as bibliometrix splits them.
#'
#' @inheritParams biblio_top
#' @param n How many countries. Default 20; `Inf` for all.
#'
#' @return A `saqr_biblio` data frame, one row per country, most papers
#'   first: `rank`, `country`, `papers`, `share` (of the papers with a
#'   country, a proportion as bibliometrix reports it), `percent`, `scp`,
#'   `mcp`, `mcp_ratio`, and, when `data` has `TC`, `citations` and
#'   `citations_per_paper`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data` or `n`, or when `AU1_CO` or
#' `AU_CO` is absent (`bibliometrix::metaTagExtraction()` adds them).
#'
#' @examples
#' papers <- data.frame(
#'   AU1_CO = c("FINLAND", "FINLAND", "SPAIN", "FINLAND"),
#'   AU_CO = c("FINLAND", "FINLAND;SPAIN", "SPAIN", "FINLAND;FINLAND"),
#'   TC = c(10, 4, 2, 0)
#' )
#' biblio_countries(papers)
#' @seealso [biblio_top()], [biblio_describe()]
#' @export
biblio_countries <- function(data, n = 20, span = NULL, every = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) return(.bb_every(data, every, \(piece) biblio_countries(piece, n = n)))
  .bb_whole(n, "n")
  .bb_needs(data, c("AU1_CO", "AU_CO"))
  counted <- .bb_table(data, "countries", NULL, ";")
  collaborating <- as.character(data$AU_CO)
  first <- as.character(data$AU1_CO)
  one_country <- !is.na(collaborating) & vapply(strsplit(collaborating, ";"), \(co) length(unique(co)) == 1L, logical(1))
  scp <- tabulate(match(first[one_country], counted$name), nbins = length(counted$name))
  table <- data.frame(rank = rank(-counted$papers, ties.method = "min"),
                      country = counted$name,
                      papers = counted$papers,
                      share = counted$papers / sum(counted$papers),
                      percent = 100 * counted$papers / sum(counted$papers),
                      scp = scp,
                      mcp = counted$papers - scp,
                      mcp_ratio = (counted$papers - scp) / counted$papers,
                      stringsAsFactors = FALSE)
  if ("TC" %in% names(data)) {
    known <- !is.na(first)
    cited <- rowsum(.bb_number(data$TC)[known], first[known], reorder = TRUE)
    size <- rowsum(rep(1, sum(known)), first[known], reorder = TRUE)
    at <- match(table$country, rownames(cited))
    table$citations <- cited[at, 1L]
    table$citations_per_paper <- cited[at, 1L] / size[at, 1L]
  }
  shown <- utils::head(table, n)
  .bb_result(shown, "countries", "countries",
             sprintf("Corresponding authors' countries: %d of %d", nrow(shown), nrow(table)))
}

# ---- biblio_describe -----------------------------------------------------------

#' The main information about a corpus
#'
#' @description
#' The figures bibliometrix's `summary()` prints as "Main Information about
#' data", computed the same way, as one tidy table with the percentages that
#' go with them.
#'
#' @inheritParams biblio_top
#' @param current_year The year ages and citations per year are counted to.
#'   Default: this year, as bibliometrix does.
#' @param references Count the distinct cited references (`CR`)? Default
#'   `TRUE`. It is the slow part on a large corpus; `FALSE` gives `NA`.
#'
#' @return A `saqr_biblio` data frame, one row per figure: `measure`, `value`
#'   and `percent` (of the papers, where the figure is a number of papers;
#'   else `NA`). The measures: `timespan_start`, `timespan_end`, `sources`,
#'   `documents`, `annual_growth_rate` (bibliometrix's compound rate, from
#'   the first and the last year), `average_annual_growth_rate` (the mean of
#'   the year-to-year percentage changes; not in bibliometrix; see
#'   [biblio_growth()]), `document_average_age`,
#'   `citations_per_document`, `citations_per_year_per_document`,
#'   `references`, one `document_type: <type>` per type, `keywords_plus`,
#'   `author_keywords`, `authors`, `author_appearances`,
#'   `authors_of_single_authored_documents`, `single_authored_documents`,
#'   `documents_per_author`, `coauthors_per_document` and
#'   `international_coauthorships_percent`. A figure whose column `data`
#'   lacks is `NA`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data`, `sep` or `current_year`.
#'
#' @references
#' Aria, M., & Cuccurullo, C. (2017). bibliometrix: An R-tool for
#' comprehensive science mapping analysis. *Journal of Informetrics*, 11(4),
#' 959-975. \doi{10.1016/j.joi.2017.08.007}
#'
#' @examples
#' papers <- data.frame(
#'   AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
#'   SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
#'   PY = c(2020, 2020, 2021, 2022),
#'   TC = c(10, 0, 5, 2),
#'   DT = c("ARTICLE", "ARTICLE", "REVIEW", "ARTICLE")
#' )
#' biblio_describe(papers, current_year = 2026)
#' @seealso [biblio_top()], [biblio_trend()], [biblio_cited()]
#' @export
biblio_describe <- function(data, sep = ";", current_year = as.numeric(format(Sys.Date(), "%Y")),
                            references = TRUE, span = NULL, every = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) return(.bb_every(data, every, \(piece) biblio_describe(piece, sep = sep, current_year = current_year,
                                                                             references = references)))
  .bb_one_string(sep, "sep")
  .bb_whole(current_year, "current_year")
  if (!(isTRUE(references) || isFALSE(references))) .bad_input("`references` must be TRUE or FALSE")
  has <- \(column) column %in% names(data)
  documents <- nrow(data)
  entries <- \(what) if (has(.bb_fields[[what]])) length(unique(.bb_tokens(data, what, NULL, sep)$term)) else NA_real_
  years <- if (has("PY")) .bb_number(data$PY) else rep(NA_real_, documents)
  dated <- years[!is.na(years)]
  citations <- if (has("TC")) .bb_number(data$TC) else rep(NA_real_, documents)
  mean_known <- \(x) if (all(is.na(x))) NA_real_ else mean(x[!is.na(x)])
  growth <- if (length(dated) > 0L) {
    first_last <- c(sum(dated == min(dated)), sum(dated == max(dated)))
    round(((first_last[2L] / first_last[1L])^(1 / (max(dated) - min(dated))) - 1) * 100, 2)
  } else {
    NA_real_
  }
  authors <- if (has("AU")) .bb_tokens(data, "authors", NULL, sep) else NULL
  single <- if (is.null(authors)) NA_real_ else sum(authors$per_paper == 1L)
  n_authors <- if (is.null(authors)) NA_real_ else length(unique(authors$term))
  types <- if (has("DT")) table(data$DT) else integer()
  international <- if (has("AU_CO")) {
    100 * sum(vapply(strsplit(as.character(data$AU_CO), sep), \(co) length(unique(co)) > 1L, logical(1))) / documents
  } else {
    NA_real_
  }
  figures <- c(
    timespan_start = if (length(dated) > 0L) min(dated) else NA_real_,
    timespan_end = if (length(dated) > 0L) max(dated) else NA_real_,
    sources = entries("sources"),
    documents = documents,
    annual_growth_rate = growth,
    average_annual_growth_rate = .bb_average_growth(.bb_per_year(years))[["value"]],
    document_average_age = current_year - mean_known(years),
    citations_per_document = mean_known(citations),
    citations_per_year_per_document = mean_known(citations / (current_year - years + 1)),
    references = if (references && has("CR")) .bb_references(data, sep) else NA_real_,
    stats::setNames(as.numeric(types), sprintf("document_type: %s", names(types))),
    keywords_plus = entries("keywords_plus"),
    author_keywords = entries("keywords"),
    authors = n_authors,
    author_appearances = if (is.null(authors)) NA_real_ else sum(authors$per_paper),
    authors_of_single_authored_documents =
      if (is.null(authors)) NA_real_ else length(unique(authors$first[authors$per_paper == 1L])),
    single_authored_documents = single,
    documents_per_author = documents / n_authors,
    coauthors_per_document = if (is.null(authors)) NA_real_ else mean(authors$per_paper),
    international_coauthorships_percent = international
  )
  of_papers <- names(figures) == "single_authored_documents" | startsWith(names(figures), "document_type: ")
  table <- data.frame(measure = names(figures), value = unname(figures),
                      percent = ifelse(of_papers, 100 * unname(figures) / documents, NA_real_),
                      stringsAsFactors = FALSE)
  .bb_result(table, "describe", "corpus", sprintf("Main information: %s papers", format(documents, big.mark = ",")))
}

# Distinct cited references, as length(tableTag(M, "CR")) counts them, a
# block of papers at a time so the split references never sit in memory at once.
.bb_references <- function(data, sep) {
  rows <- if ("SR" %in% names(data)) which(!duplicated(data$SR)) else seq_len(nrow(data))
  cited <- as.character(data$CR)[rows]
  blocks <- split(seq_along(cited), ceiling(seq_along(cited) / 50000))
  distinct <- lapply(blocks, \(block) {
    term <- trimws(.bb_squash(unlist(strsplit(cited[block], sep), use.names = FALSE)))
    unique(term[!is.na(term) & nzchar(term)])
  })
  length(unique(unlist(distinct, use.names = FALSE)))
}

# ---- biblio_distribution -------------------------------------------------------

#' How the papers are spread: papers per author, per source, citations per paper
#'
#' @description
#' The frequency distribution behind a count: how many authors have 1, 2,
#' 3 ... papers, how many sources, or how many papers have 0, 1, 2 ...
#' citations, with a second table of its summary statistics. Fields are
#' counted as [biblio_top()] counts them.
#'
#' @inheritParams biblio_top
#' @param what `"citations"` (`TC`, citations per paper) or a field of
#'   [biblio_top()] (papers per entry). Default `"authors"`.
#'
#' @return A `saqr_biblio` data frame, one row per value: `value` (papers per
#'   entry, or citations per paper), `count` (entries, or papers, with that
#'   value), `percent` and `cumulative_percent`. A second table,
#'   `as.data.frame(x, what = "summary")`, has one row per statistic
#'   (`measure`, `value`): `n`, `mean`, `sd`, `median`, `q25`, `q75`, `p90`,
#'   `p99` and `max`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data` or a missing column. Papers
#' without a citation count are left out of `"citations"`, with a message.
#'
#' @examples
#' papers <- data.frame(
#'   AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
#'   TC = c(10, 0, 5, 0)
#' )
#' spread <- biblio_distribution(papers)
#' spread
#' as.data.frame(spread, what = "summary")
#' biblio_distribution(papers, what = "citations")
#' @seealso [biblio_top()], [biblio_lotka()], [biblio_dominance()]
#' @export
biblio_distribution <- function(data,
                                what = c("authors", "sources", "institutions", "countries", "keywords",
                                         "keywords_plus", "citations"),
                                column = NULL, sep = ";", span = NULL, every = NULL) {
  what <- match.arg(what)
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) {
    if (what == "citations" && "TC" %in% names(data) && anyNA(data$TC)) {
      message(sprintf("biblio_distribution: %d papers without a citation count are left out", sum(is.na(data$TC))))
    }
    return(.bb_every(data, every, \(piece) suppressMessages(biblio_distribution(piece, what = what, column = column, sep = sep))))
  }
  .bb_one_string(sep, "sep")
  if (what == "citations") {
    .bb_needs(data, "TC")
    cited <- .bb_number(data$TC)
    if (anyNA(cited)) message(sprintf("biblio_distribution: %d papers without a citation count are left out", sum(is.na(cited))))
    return(.bb_build_distribution(cited[!is.na(cited)], "citations", "Citations per paper", "papers"))
  }
  counted <- .bb_table(data, what, column, sep)
  .bb_build_distribution(counted$papers, what, sprintf("Papers per entry of %s", .bb_label(what, column)), "entries")
}

.bb_build_distribution <- function(values, what, label, unit) {
  level <- sort(unique(values))
  count <- tabulate(match(values, level), nbins = length(level))
  table <- data.frame(value = level, count = count, percent = 100 * count / sum(count),
                      cumulative_percent = 100 * cumsum(count) / sum(count))
  quantiles <- stats::quantile(values, c(0.5, 0.25, 0.75, 0.9, 0.99), names = FALSE)
  statistics <- data.frame(measure = c("n", "mean", "sd", "median", "q25", "q75", "p90", "p99", "max"),
                           value = c(length(values), mean(values), stats::sd(values), quantiles, max(values)),
                           stringsAsFactors = FALSE)
  .bb_result(table, "distribution", what,
             sprintf("%s: %s %s, mean %.2f, median %g, maximum %s", label, format(length(values), big.mark = ","),
                     unit, mean(values), quantiles[1L], format(max(values), big.mark = ",")),
             extra = list(tables = list(summary = statistics), unit = unit))
}

# ---- biblio_lotka --------------------------------------------------------------

# Every piece of a field, empty ones too, as stringr::str_split() gives them
# (strsplit() drops a trailing empty piece); a missing field is one missing piece.
.bb_pieces <- function(values, sep) {
  values <- as.character(values)
  parts <- strsplit(paste0(values, sep, "\001"), sep, fixed = TRUE)
  row <- rep.int(seq_along(parts), lengths(parts))
  term <- unlist(parts, use.names = FALSE)
  real <- term != "\001"
  row <- row[real]
  term <- term[real]
  term[is.na(values)[row]] <- NA_character_
  list(row = row, term = term)
}

# The Riemann zeta function for a > 1: the first terms summed, the tail by
# the Euler-Maclaurin formula.
.bb_zeta <- function(a, terms = 2000L) {
  k <- seq_len(terms - 1L)
  sum(k^-a) + terms^(1 - a) / (a - 1) + terms^-a / 2 + a * terms^(-a - 1) / 12
}

#' Lotka's law of author productivity
#'
#' @description
#' The number of authors who wrote 1, 2, 3 ... papers, against Lotka's law.
#' The table and the regression fit are those of `bibliometrix::lotka()`:
#' the exponent `beta` and constant from a least-squares line on the
#' log-log proportions, `r_squared`, and its two Kolmogorov-Smirnov
#' comparisons (with `beta = 2`, and with the fitted exponent).
#'
#' The second table adds `beta_mle`, the maximum-likelihood exponent of a
#' discrete power law over all authors (Clauset, Shalizi and Newman, 2009),
#' with a Wald interval. It weights every author equally, where the
#' regression weights every productivity level equally, so it is the better
#' estimate when a few very productive authors stretch the tail.
#'
#' Authors are read as bibliometrix reads them here: a missing author list
#' and an empty author count as one author each.
#'
#' @inheritParams biblio_top
#' @param conf_level Level of the interval of `beta_mle`. Default 0.95.
#'
#' @return A `saqr_biblio` data frame, one row per number of papers:
#'   `papers_written`, `authors`, `proportion`, `theoretical` (Lotka's law
#'   with exponent 2) and `fitted` (with the regression exponent), the last
#'   two summing to 1. A second table, `as.data.frame(x, what = "fit")`, has
#'   one row per statistic: `measure`, `value`, `conf_low`, `conf_high`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data` or `conf_level`, a missing
#' `AU`, or when every author has the same number of papers.
#'
#' @references
#' Lotka, A. J. (1926). The frequency distribution of scientific
#' productivity. *Journal of the Washington Academy of Sciences*, 16(12),
#' 317-323.
#'
#' Clauset, A., Shalizi, C. R., & Newman, M. E. J. (2009). Power-law
#' distributions in empirical data. *SIAM Review*, 51(4), 661-703.
#' \doi{10.1137/070710111}
#'
#' @examples
#' papers <- data.frame(AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M", "KIM J;RAO P"))
#' law <- biblio_lotka(papers)
#' law
#' as.data.frame(law, what = "fit")
#' @seealso [biblio_distribution()], [biblio_bradford()]
#' @export
biblio_lotka <- function(data, sep = ";", conf_level = 0.95, span = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span)
  .bb_one_string(sep, "sep")
  .bb_needs(data, "AU")
  if (!(is.numeric(conf_level) && length(conf_level) == 1L && !is.na(conf_level) && conf_level > 0 && conf_level < 1)) {
    .bad_input("`conf_level` must be one number between 0 and 1")
  }
  author <- trimws(.bb_pieces(data$AU, sep)$term)
  written <- tabulate(match(author, unique(author)))
  level <- sort(unique(written))
  if (length(level) < 2L) .bad_input("Lotka's law needs authors with different numbers of papers")
  authors <- tabulate(match(written, level), nbins = length(level))
  proportion <- authors / sum(authors)
  line <- stats::lm(log10(proportion) ~ log10(level))
  intercept <- unname(stats::coef(line)[1L])
  beta <- abs(unname(stats::coef(line)[2L]))
  theoretical <- 10^(intercept - 2 * log10(level))
  fitted <- 10^(intercept - beta * log10(level))
  table <- data.frame(papers_written = level, authors = authors, proportion = proportion,
                      theoretical = theoretical / sum(theoretical), fitted = fitted / sum(fitted))
  with_two <- .bb_ks(table$proportion, table$theoretical)
  with_fit <- .bb_ks(table$proportion, table$fitted)
  mle <- .bb_power_law(written, conf_level)
  fit <- data.frame(
    measure = c("beta", "constant", "r_squared", "ks_beta2_statistic", "ks_beta2_p_value", "ks_fitted_statistic",
                "ks_fitted_p_value", "beta_mle"),
    value = c(beta, 10^intercept, summary(line)$r.squared, unname(with_two$statistic), with_two$p.value,
              unname(with_fit$statistic), with_fit$p.value, mle[["estimate"]]),
    conf_low = c(rep(NA_real_, 7L), mle[["low"]]), conf_high = c(rep(NA_real_, 7L), mle[["high"]]),
    stringsAsFactors = FALSE)
  .bb_result(table, "lotka", "authors",
             sprintf("Lotka's law: %s authors; beta %.3f (regression), %.3f (maximum likelihood)",
                     format(sum(authors), big.mark = ","), beta, mle[["estimate"]]),
             extra = list(tables = list(fit = fit)))
}

# The maximum-likelihood exponent of a discrete power law on counts of 1 or
# more, p(x) = x^-a / zeta(a), with a Wald interval from the curvature.
.bb_power_law <- function(counts, conf_level) {
  n <- length(counts)
  log_sum <- sum(log(counts))
  log_likelihood <- \(a) -n * log(.bb_zeta(a)) - a * log_sum
  # Up to 200: when nearly every author has one paper the exponent passes 20
  # (it is about log2(authors) when a single author has two).
  best <- stats::optimize(log_likelihood, interval = c(1.0001, 200), maximum = TRUE, tol = 1e-10)
  estimate <- best$maximum
  step <- 1e-3
  curvature <- (log_likelihood(estimate + step) - 2 * best$objective + log_likelihood(estimate - step)) / step^2
  if (estimate > 199.9 || !is.finite(curvature) || curvature >= 0) {
    warning(warningCondition("the maximum-likelihood exponent of Lotka's law did not settle inside (1, 200)",
                             class = "saqrmisc_no_converge", call = NULL))
    return(c(estimate = estimate, low = NA_real_, high = NA_real_))
  }
  half <- stats::qnorm(1 - (1 - conf_level) / 2) / sqrt(-curvature)
  c(estimate = estimate, low = estimate - half, high = estimate + half)
}

# ---- biblio_bradford -----------------------------------------------------------

#' Bradford's law: the core sources
#'
#' @description
#' Ranks the sources by papers and cuts them into Bradford's three zones,
#' each holding about a third of the papers: zone 1 is the core. The table,
#' the zones and the fit of the cumulative papers on the log of the rank are
#' those of `bibliometrix::bradford()`, which reads `SO` as it is written.
#' One case differs on purpose: when the core alone holds two thirds of the
#' papers there is no zone 2, where bibliometrix 5.5.0 relabels the core as
#' zone 2.
#'
#' @inheritParams biblio_top
#'
#' @return A `saqr_biblio` data frame, one row per source: `source`, `rank`,
#'   `papers`, `cumulative_papers` and `zone`. Two more tables:
#'   `as.data.frame(x, what = "zones")`, one row per zone (`zone`,
#'   `sources`, `percent_sources`, `papers`, `percent_papers`), and
#'   `as.data.frame(x, what = "fit")`, one row per statistic (`measure`,
#'   `value`): `intercept`, `slope`, `r_squared`, `multiplier` (Bradford's
#'   `k`, the mean ratio of sources between consecutive zones; `NA` when a
#'   zone is empty), `ks_statistic` and `ks_p_value`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data`, a missing `SO`, or fewer
#' than two sources.
#'
#' @references
#' Bradford, S. C. (1934). Sources of information on specific subjects.
#' *Engineering*, 137, 85-86.
#'
#' @examples
#' papers <- data.frame(SO = c(rep("JOURNAL A", 6), rep("JOURNAL B", 3), "JOURNAL C", "JOURNAL D", "JOURNAL E"))
#' core <- biblio_bradford(papers)
#' core
#' as.data.frame(core, what = "zones")
#' @seealso [biblio_top()], [biblio_dominance()], [biblio_lotka()]
#' @export
biblio_bradford <- function(data, span = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span)
  .bb_needs(data, "SO")
  written <- as.character(data$SO)
  counted <- .bb_count(written[!is.na(written)])
  sources <- length(counted$name)
  if (sources < 2L) .bad_input("Bradford's law needs at least two sources")
  papers <- as.numeric(counted$papers)
  total <- sum(papers)
  held <- cumsum(papers)
  place <- seq_len(sources)
  line <- stats::lm(held ~ log(place))
  first_end <- min(sum(held <= total / 3) + 1L, sources)
  second_end <- min(sum(held <= 2 * total / 3) + 1L, sources)
  zone <- rep("Zone 3", sources)
  zone[seq_len(first_end)] <- "Zone 1"
  # Zone 2 only where it has sources of its own: when the core already holds
  # two thirds of the papers, bibliometrix 5.5.0 writes "Zone 2" over the core.
  if (second_end > first_end) zone[seq(first_end + 1L, second_end)] <- "Zone 2"
  table <- data.frame(source = counted$name, rank = place, papers = papers, cumulative_papers = held, zone = zone,
                      stringsAsFactors = FALSE)
  zone_names <- c("Zone 1", "Zone 2", "Zone 3")
  in_zone <- tabulate(match(zone, zone_names), nbins = 3L)
  papers_in <- .bb_sum_by(papers, match(zone, zone_names), 3L)
  zones <- data.frame(zone = zone_names, sources = in_zone, percent_sources = 100 * in_zone / sources,
                      papers = papers_in, percent_papers = 100 * papers_in / total, stringsAsFactors = FALSE)
  multiplier <- if (all(in_zone > 0L)) (in_zone[2L] / in_zone[1L] + in_zone[3L] / in_zone[2L]) / 2 else NA_real_
  expected <- pmin(pmax(unname(stats::fitted(line)) / total, 0), 1)
  compared <- .bb_ks(held / total, expected)
  fit <- data.frame(measure = c("intercept", "slope", "r_squared", "multiplier", "ks_statistic", "ks_p_value"),
                    value = c(unname(stats::coef(line)), summary(line)$r.squared, multiplier,
                              unname(compared$statistic), compared$p.value),
                    stringsAsFactors = FALSE)
  .bb_result(table, "bradford", "sources",
             sprintf("Bradford's law: %s sources; the core is %s (%.1f%%) with %.1f%% of the papers",
                     format(sources, big.mark = ","), format(in_zone[1L], big.mark = ","),
                     100 * in_zone[1L] / sources, 100 * papers_in[1L] / total),
             extra = list(tables = list(zones = zones, fit = fit), fitted = unname(stats::fitted(line))))
}

# ---- biblio_hindex -------------------------------------------------------------

#' h-, g- and m-index of authors or sources
#'
#' @description
#' The impact indices of every author or source in the corpus, from the
#' citations of its papers there: the values of `bibliometrix::Hindex()`.
#'
#' * `h_index`: the largest h with h papers cited at least h times (Hirsch,
#'   2005);
#' * `g_index`: the largest g whose g most cited papers have at least g
#'   squared citations together, g not above the number of papers (Egghe,
#'   2006);
#' * `m_index`: `h_index` over the years since the first paper, counted to
#'   `current_year`.
#'
#' Papers without a citation count are left out. Author names are read as
#' bibliometrix reads them here (commas and repeated spaces made one space).
#' Unlike bibliometrix, an author or source whose papers have no citations
#' is kept, with an index of 0, and a missing name is not an entry.
#'
#' @inheritParams biblio_top
#' @param what `"authors"` (default) or `"sources"`.
#' @param current_year The year the m-index is counted to. Default: this
#'   year, as bibliometrix does.
#'
#' @return A `saqr_biblio` data frame, one row per author or source, highest
#'   `h_index` first (then `g_index`, citations, name): `name`, `h_index`,
#'   `g_index`, `m_index`, `citations`, `papers` and `first_year`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data`, `n` or `current_year`, or
#' when `TC`, `PY` or the name column is absent.
#'
#' @references
#' Hirsch, J. E. (2005). An index to quantify an individual's scientific
#' research output. *Proceedings of the National Academy of Sciences*,
#' 102(46), 16569-16572. \doi{10.1073/pnas.0507655102}
#'
#' Egghe, L. (2006). Theory and practise of the g-index. *Scientometrics*,
#' 69(1), 131-152. \doi{10.1007/s11192-006-0144-7}
#'
#' @examples
#' papers <- data.frame(
#'   AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
#'   SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
#'   TC = c(10, 3, 5, 0),
#'   PY = c(2020, 2021, 2021, 2022)
#' )
#' biblio_hindex(papers, current_year = 2026)
#' biblio_hindex(papers, what = "sources", current_year = 2026)
#' @seealso [biblio_cited()], [biblio_top()]
#' @export
biblio_hindex <- function(data, what = c("authors", "sources"), n = 20, sep = ";",
                          current_year = as.numeric(format(Sys.Date(), "%Y")), span = NULL, every = NULL) {
  what <- match.arg(what)
  .bb_check(data)
  data <- .bb_span(data, span)
  if (!is.null(every)) return(.bb_every(data, every, \(piece) biblio_hindex(piece, what = what, n = n, sep = sep, current_year = current_year)))
  .bb_whole(n, "n")
  .bb_one_string(sep, "sep")
  .bb_whole(current_year, "current_year")
  .bb_needs(data, c("TC", "PY", if (what == "authors") "AU" else "SO"))
  cited <- .bb_number(data$TC)
  rows <- which(!is.na(cited))
  if (what == "authors") {
    names_written <- gsub("\\s+", " ", gsub(",", " ", as.character(data$AU)[rows], fixed = TRUE))
    parts <- strsplit(names_written, sep)
    row <- rep.int(rows, lengths(parts))
    term <- trimws(unlist(parts, use.names = FALSE))
  } else {
    row <- rows
    term <- as.character(data$SO)[rows]
  }
  known <- !is.na(term)
  row <- row[known]
  term <- term[known]
  entries <- unique(term)
  code <- match(term, entries)
  size <- tabulate(code, nbins = length(entries))
  # Each entry's papers, most cited first, and each paper's place among them.
  by_citations <- order(code, -cited[row], method = "radix")
  sorted <- cited[row][by_citations]
  group <- code[by_citations]
  place <- seq_along(sorted) - rep.int(cumsum(size) - size, size)
  running <- cumsum(sorted)
  before <- c(0, running[cumsum(size)])[seq_along(size)]
  together <- running - rep.int(before, size)
  years <- .bb_number(data$PY)[row]
  by_year <- order(code, years, method = "radix")
  first_year <- years[by_year][cumsum(size) - size + 1L]
  first_year[as.vector(rowsum(as.integer(is.na(years)), code, reorder = TRUE)) > 0L] <- NA_real_
  h <- as.vector(rowsum(as.integer(sorted >= place), group, reorder = TRUE))
  table <- data.frame(name = entries, h_index = h,
                      g_index = as.vector(rowsum(as.integer(together >= place^2), group, reorder = TRUE)),
                      m_index = h / (current_year - first_year + 1),
                      citations = as.vector(rowsum(sorted, group, reorder = TRUE)),
                      papers = size, first_year = first_year, stringsAsFactors = FALSE)
  table <- table[order(-table$h_index, -table$g_index, -table$citations, table$name, method = "radix"), ]
  shown <- utils::head(table, n)
  .bb_result(shown, "hindex", what,
             sprintf("h-index of %s: %s of %s", what, format(nrow(shown), big.mark = ","),
                     format(nrow(table), big.mark = ",")))
}

# ---- biblio_collaboration ------------------------------------------------------

#' Collaboration among authors, in all and by year
#'
#' @description
#' The standard indicators of co-authorship, for the whole corpus and for
#' each year:
#'
#' * `authors_per_paper`: mean authors per paper (bibliometrix's "Co-Authors
#'   per Doc");
#' * `degree_of_collaboration`: multi-authored papers over all papers
#'   (Subramanyam, 1983);
#' * `collaboration_index`: authors of multi-authored papers over
#'   multi-authored papers, as bibliometrix's `summary()` computes it;
#' * `collaboration_coefficient`: `1 - mean(1 / authors)`, 0 when every
#'   paper has one author and nearer 1 the more authors share each paper
#'   (Ajiferuke, Burell and Tague, 1988), and `modified_coefficient`, the
#'   same times `authors / (authors - 1)`, with `authors` the distinct
#'   authors of the period, so that it is 1 when every author is on every
#'   paper (Savanur and Srikanth, 2010).
#'
#' Authors are counted as [biblio_top()] counts them.
#'
#' @inheritParams biblio_top
#' @param year The publication-year column. Default `"PY"`; with `NULL`, or
#'   when `data` has no such column, only the row for the whole corpus.
#'
#' @return A `saqr_biblio` data frame, one row for `"all"` and one per year:
#'   `period`, `papers` (with at least one author), `single_authored`,
#'   `multi_authored`, `authors`, `authors_per_paper`,
#'   `degree_of_collaboration`, `collaboration_index`,
#'   `collaboration_coefficient` and `modified_coefficient`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data` or a missing `AU`. A message
#' counts the papers without authors, which are left out.
#'
#' @references
#' Subramanyam, K. (1983). Bibliometric studies of research collaboration:
#' A review. *Journal of Information Science*, 6(1), 33-38.
#' \doi{10.1177/016555158300600105}
#'
#' Ajiferuke, I., Burell, Q., & Tague, J. (1988). Collaborative coefficient:
#' A single measure of the degree of collaboration in research.
#' *Scientometrics*, 14(5-6), 421-433. \doi{10.1007/BF02017100}
#'
#' Savanur, K., & Srikanth, R. (2010). Modified collaborative coefficient: A
#' new measure for quantifying the degree of research collaboration.
#' *Scientometrics*, 84(2), 365-371. \doi{10.1007/s11192-009-0100-4}
#'
#' @examples
#' papers <- data.frame(
#'   AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
#'   PY = c(2020, 2020, 2021, 2021)
#' )
#' biblio_collaboration(papers)
#' @seealso [biblio_describe()], [biblio_dominance_factor()]
#' @export
biblio_collaboration <- function(data, year = "PY", sep = ";", span = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span, year)
  .bb_one_string(sep, "sep")
  .bb_needs(data, "AU")
  tokens <- .bb_tokens(data, "authors", NULL, sep)
  size <- tokens$per_paper
  # A missing author list is no author, not one (bibliometrix counts it as one in its main information).
  size[is.na(data$AU)] <- 0L
  if (any(size == 0L)) message(sprintf("biblio_collaboration: %d papers without authors are left out", sum(size == 0L)))
  years <- if (!is.null(year) && year %in% names(data)) .bb_number(data[[year]]) else rep(NA_real_, nrow(data))
  periods <- sort(unique(years[!is.na(years) & size > 0L]))
  one <- \(label, inside) {
    with_authors <- inside & size > 0L
    papers <- sum(with_authors)
    multi <- sum(with_authors & size > 1L)
    authors <- length(unique(tokens$term[inside[tokens$row]]))
    solo_leads <- length(unique(tokens$first[with_authors & size == 1L]))
    coefficient <- 1 - mean(1 / size[with_authors])
    data.frame(period = label, papers = papers, single_authored = papers - multi, multi_authored = multi,
               authors = authors, authors_per_paper = mean(size[with_authors]),
               degree_of_collaboration = multi / papers,
               collaboration_index = if (multi > 0L) (authors - solo_leads) / multi else NA_real_,
               collaboration_coefficient = coefficient,
               modified_coefficient = if (authors > 1L) coefficient * authors / (authors - 1) else NA_real_,
               stringsAsFactors = FALSE)
  }
  by_year <- lapply(periods, \(y) one(format(y), !is.na(years) & years == y))
  table <- do.call(rbind, c(list(one("all", rep(TRUE, nrow(data)))), by_year))
  .bb_result(table, "collaboration", "authors",
             sprintf("Collaboration: %.1f%% of %s papers multi-authored, %.2f authors per paper",
                     100 * table$degree_of_collaboration[1L], format(table$papers[1L], big.mark = ","),
                     table$authors_per_paper[1L]))
}

# ---- biblio_growth -------------------------------------------------------------

# The papers of each year from the first to the last, years without papers included.
.bb_per_year <- function(years) {
  years <- years[!is.na(years)]
  if (length(years) == 0L) return(integer())
  period <- seq(min(years), max(years))
  tabulate(match(years, period), nbins = length(period))
}

# The average annual growth rate from the papers of consecutive years: the
# mean of the year-to-year percentage changes, over every pair whose first
# year has papers (a change from no papers has no percentage). `low` and
# `high` are the t interval of that mean.
.bb_average_growth <- function(papers, conf_level = 0.95) {
  none <- c(value = NA_real_, low = NA_real_, high = NA_real_, changes = 0)
  if (length(papers) < 2L) return(none)
  earlier <- papers[-length(papers)]
  change <- (100 * (papers[-1L] / earlier - 1))[earlier > 0L]
  if (length(change) == 0L) return(none)
  reach <- if (length(change) > 1L) {
    stats::qt(1 - (1 - conf_level) / 2, df = length(change) - 1L) * stats::sd(change) / sqrt(length(change))
  } else {
    NA_real_
  }
  c(value = mean(change), low = mean(change) - reach, high = mean(change) + reach, changes = length(change))
}

#' The growth of the annual production
#'
#' @description
#' Fits exponential growth to the papers per year and gives the yearly
#' growth rate and the doubling time with confidence intervals. The model is
#' a Poisson regression of the count on the year with the dispersion
#' estimated (quasi-Poisson), so a year without papers needs no special
#' treatment and the intervals widen when the counts scatter more than a
#' Poisson count would. Two simpler rates stand beside it:
#'
#' * `cagr_percent`: the compound annual growth rate of bibliometrix's
#'   `summary()`, from the first and the last year alone;
#' * `average_growth_percent`: the average annual growth rate, the mean of
#'   the year-to-year percentage changes, over every pair of consecutive
#'   years whose first year has papers, with the t interval of that mean. A
#'   few papers in the early years make single changes very large, and the
#'   mean with them: read it beside the other two.
#'
#' The last year of a corpus is often incomplete and pulls the rate down:
#' compare the result with `drop_last = TRUE`.
#'
#' @inheritParams biblio_top
#' @param year The publication-year column. Default `"PY"`.
#' @param drop_last Leave the last year out of the fit? Default `FALSE`.
#' @param conf_level Level of the intervals. Default 0.95.
#'
#' @return A `saqr_biblio` data frame, one row per measure: `measure`,
#'   `value`, `conf_low`, `conf_high`. The measures: `years`, `papers`,
#'   `cagr_percent`, `average_growth_percent`, `growth_percent_per_year`,
#'   `doubling_time_years` (an
#'   interval reaching `Inf` when no growth cannot be ruled out) and
#'   `dispersion`. A second table, `as.data.frame(x, what = "fitted")`, has
#'   one row per year: `year`, `papers`, `fitted`.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data`, a missing year column or
#' fewer than three years. Warns `saqrmisc_no_converge` when the regression
#' does not converge.
#'
#' @examples
#' papers <- data.frame(PY = rep(2015:2024, times = c(2, 3, 3, 5, 6, 8, 11, 13, 18, 22)))
#' grown <- biblio_growth(papers)
#' grown
#' as.data.frame(grown, what = "fitted")
#' @seealso [biblio_trend()], [biblio_describe()]
#' @export
biblio_growth <- function(data, year = "PY", drop_last = FALSE, conf_level = 0.95, span = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span, year)
  .bb_one_string(year, "year")
  .bb_needs(data, year)
  if (!(isTRUE(drop_last) || isFALSE(drop_last))) .bad_input("`drop_last` must be TRUE or FALSE")
  if (!(is.numeric(conf_level) && length(conf_level) == 1L && !is.na(conf_level) && conf_level > 0 && conf_level < 1)) {
    .bad_input("`conf_level` must be one number between 0 and 1")
  }
  years <- .bb_number(data[[year]])
  years <- years[!is.na(years)]
  if (length(years) == 0L) .bad_input(sprintf("`%s` holds no year", year))
  period <- seq(min(years), max(years) - if (drop_last) 1 else 0)
  if (length(period) < 3L) .bad_input("the growth of the production needs at least three years")
  papers <- tabulate(match(years, period), nbins = length(period))
  model <- stats::glm(papers ~ period, family = stats::quasipoisson())
  if (!model$converged) {
    warning(warningCondition("the growth regression did not converge", class = "saqrmisc_no_converge", call = NULL))
  }
  fitted_line <- summary(model)
  slope <- fitted_line$coefficients[2L, 1L]
  reach <- stats::qt(1 - (1 - conf_level) / 2, df = length(period) - 2L) * fitted_line$coefficients[2L, 2L]
  rate <- \(b) (exp(b) - 1) * 100
  doubling <- \(b) if (b > 0) log(2) / b else Inf
  observed <- papers[papers > 0L]
  measured <- period[papers > 0L]
  cagr <- round(((observed[length(observed)] / observed[1L])^(1 / (max(measured) - min(measured))) - 1) * 100, 2)
  average <- .bb_average_growth(papers, conf_level)
  table <- data.frame(
    measure = c("years", "papers", "cagr_percent", "average_growth_percent", "growth_percent_per_year",
                "doubling_time_years", "dispersion"),
    value = c(length(period), sum(papers), cagr, average[["value"]], rate(slope), doubling(slope),
              fitted_line$dispersion),
    conf_low = c(NA, NA, NA, average[["low"]], rate(slope - reach), doubling(slope + reach), NA),
    conf_high = c(NA, NA, NA, average[["high"]], rate(slope + reach), doubling(slope - reach), NA),
    stringsAsFactors = FALSE)
  curve <- data.frame(year = period, papers = papers, fitted = unname(stats::fitted(model)))
  .bb_result(table, "growth", "documents",
             sprintf("Growth %d to %d: %.2f%% a year (%g%% interval %.2f to %.2f)", min(period), max(period), rate(slope),
                     100 * conf_level, rate(slope - reach), rate(slope + reach)),
             extra = list(tables = list(fitted = curve)))
}

# ---- biblio: everything at once ------------------------------------------------

#' Describe a corpus: every descriptive table in one call
#'
#' @description
#' Runs the descriptive verbs on a bibliometrix data frame and returns their
#' tables together: the main information, the annual production and its
#' growth, collaboration, the most cited papers, countries, Lotka's and
#' Bradford's laws, h-indices, and for each field (sources, authors,
#' institutions, countries, keywords, Keywords Plus, document types) its
#' ranking, thresholds, concentration, distribution and trend. A table
#' whose columns `data` lacks is left out, and a message says which.
#'
#' Each field is read once and its tables are built from that reading; with
#' `cores` above 1 the fields are worked on side by side.
#'
#' @inheritParams biblio_top
#' @inheritParams biblio_threshold
#' @inheritParams biblio_dominance
#' @inheritParams biblio_describe
#' @param what The fields to describe. Default `NULL`: every field of
#'   [biblio_top()] whose column `data` has.
#' @param n Rows in each ranking. Default 20.
#' @param cores Processes to work on the fields with. Default 1. The result
#'   does not depend on it. Windows runs on one.
#' @param x,object A `saqr_biblio_report` object.
#' @param row.names,optional Unused; present for the generic.
#' @param ... Unused.
#'
#' @return A `saqr_biblio_report`: the tables, each a `saqr_biblio` data
#'   frame as its own verb returns it. `print()` lists them;
#'   `summary()` gives one row per table (`table`, `result`, `what`, `rows`,
#'   `title`); `as.data.frame(x, what = "top_sources")` gives one table as a
#'   plain data frame (default `"describe"`), and `plot(x, what = ...)` its
#'   figure. The tables are named `describe`, `production`, `growth`,
#'   `collaboration`, `cited`, `countries`, `lotka`, `bradford`,
#'   `dominance_factor`, `hindex_authors`, `hindex_sources`,
#'   `distribution_citations`, and `top_<field>`, `threshold_<field>`,
#'   `dominance_<field>`, `distribution_<field>` and `trend_<field>` for
#'   each field. With `every`, also `periods_describe` and
#'   `periods_top_<field>`: the main information and the ranking of each
#'   period.
#'
#' @section Errors:
#' Raises `saqrmisc_bad_input` for a bad `data` or argument, or a `what`
#' that is not a field. Warns `saqrmisc_serial` when `cores` is above 1 on
#' Windows.
#'
#' @examples
#' papers <- data.frame(
#'   AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M", "KIM J;RAO P"),
#'   SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A", "JOURNAL C"),
#'   PY = c(2020, 2020, 2021, 2022, 2022),
#'   TC = c(10, 0, 5, 2, 1),
#'   DE = c("CHATBOT; LEARNING", "CHATBOT", NA, "LEARNING; TUTORING", "CHATBOT")
#' )
#' report <- biblio(papers, current_year = 2026)
#' report
#' summary(report)
#' as.data.frame(report, what = "top_authors")
#' plot(report, what = "top_authors")
#' @seealso [biblio_describe()], [biblio_top()], [biblio_threshold()],
#'   [biblio_dominance()], [biblio_distribution()], [biblio_trend()],
#'   [biblio_growth()], [biblio_collaboration()], [biblio_lotka()],
#'   [biblio_bradford()], [biblio_hindex()], [biblio_cited()],
#'   [biblio_countries()], [biblio_dominance_factor()]
#' @export
biblio <- function(data, what = NULL, n = 20, min_papers = c(1, 2, 5, 10, 20, 50, 100), top = c(0.01, 0.05, 0.10),
                   current_year = as.numeric(format(Sys.Date(), "%Y")), references = TRUE, cores = 1, sep = ";",
                   span = NULL, every = NULL) {
  .bb_check(data)
  data <- .bb_span(data, span)
  .bb_whole(n, "n")
  .bb_whole(cores, "cores")
  .bb_whole(current_year, "current_year")
  .bb_one_string(sep, "sep")
  .bb_check_thresholds(min_papers)
  .bb_check_top(top)
  if (!(isTRUE(references) || isFALSE(references))) .bad_input("`references` must be TRUE or FALSE")
  if (!is.null(every)) {
    .bb_whole(every, "every")
    if (!is.finite(every)) .bad_input("`every` must be a number of years, such as 10")
  }
  fields <- names(.bb_fields)
  if (is.null(what)) what <- fields[.bb_fields %in% names(data)]
  if (!(is.character(what) && all(what %in% fields))) {
    .bad_input(sprintf("`what` must be fields among %s", paste(sprintf("\"%s\"", fields), collapse = ", ")))
  }
  years <- if ("PY" %in% names(data)) .bb_number(data$PY) else NULL
  citations <- if ("TC" %in% names(data)) .bb_number(data$TC) else NULL
  dated <- !is.null(years) && !all(is.na(years))
  for_field <- \(field) \() {
    counted <- .bb_table(data, field, NULL, sep)
    tables <- list(top = .bb_build_top(counted, nrow(data), field, NULL, n),
                   threshold = .bb_build_threshold(counted, field, NULL, min_papers),
                   dominance = .bb_build_dominance(counted, nrow(data), field, NULL, top),
                   distribution = .bb_build_distribution(counted$papers, field,
                                                         sprintf("Papers per entry of %s", .bb_label(field, NULL)),
                                                         "entries"),
                   trend = if (dated) .bb_build_trend(counted, years, field, NULL, min(n, 10), citations),
                   periods_top = if (dated && !is.null(every)) biblio_top(data, what = field, n = n, sep = sep,
                                                                          every = every))
    tables <- Filter(Negate(is.null), tables)
    stats::setNames(tables, sprintf("%s_%s", names(tables), field))
  }
  one <- \(name, table) \() stats::setNames(list(table()), name)
  jobs <- c(
    list(one("describe", \() biblio_describe(data, sep = sep, current_year = current_year, references = references)),
         one("production", \() biblio_trend(data)),
         one("growth", \() biblio_growth(data)),
         one("collaboration", \() biblio_collaboration(data, sep = sep)),
         one("cited", \() biblio_cited(data, n = n, current_year = current_year)),
         one("countries", \() biblio_countries(data, n = n)),
         one("lotka", \() biblio_lotka(data, sep = sep)),
         one("bradford", \() biblio_bradford(data)),
         one("dominance_factor", \() biblio_dominance_factor(data, n = n, sep = sep)),
         one("hindex_authors", \() biblio_hindex(data, what = "authors", n = n, sep = sep, current_year = current_year)),
         one("hindex_sources", \() biblio_hindex(data, what = "sources", n = n, sep = sep, current_year = current_year)),
         one("distribution_citations", \() biblio_distribution(data, what = "citations")),
         if (!is.null(every)) {
           one("periods_describe", \() biblio_describe(data, sep = sep, current_year = current_year,
                                                       references = references, every = every))
         }),
    lapply(what, for_field))
  jobs <- Filter(Negate(is.null), jobs)
  # A table that cannot be made from this data is left out and named; any other failure stops the run.
  attempt <- \(job) tryCatch(suppressMessages(job()), saqrmisc_bad_input = \(e) conditionMessage(e))
  done <- .bb_parallel(jobs, attempt, cores)
  skipped <- unique(unlist(Filter(is.character, done)))
  tables <- unlist(Filter(is.list, done), recursive = FALSE)
  if (length(skipped) > 0L) {
    message(sprintf("biblio: %d table(s) left out: %s", length(skipped), paste(skipped, collapse = "; ")))
  }
  structure(tables, class = "saqr_biblio_report", papers = nrow(data))
}

.bb_check_thresholds <- function(min_papers) {
  ok <- is.numeric(min_papers) && length(min_papers) >= 1L && !anyNA(min_papers) && all(min_papers >= 1) &&
    isTRUE(all.equal(min_papers, round(min_papers)))
  if (!ok) .bad_input("`min_papers` must be whole numbers, 1 or more")
  invisible(min_papers)
}

.bb_check_top <- function(top) {
  if (!(is.numeric(top) && length(top) >= 1L && !anyNA(top) && all(top > 0 & top <= 1))) {
    .bad_input("`top` must be proportions above 0 and up to 1")
  }
  invisible(top)
}

# A process that died (out of memory, killed) leaves NULL where its result
# should be: that is a failure, never an empty result.
.bb_delivered <- function(results) {
  lost <- vapply(results, is.null, logical(1))
  if (any(lost)) {
    stop(errorCondition(sprintf("%d of %d parallel tasks returned nothing: a process ended early, often for lack of memory; try fewer `cores`",
                                sum(lost), length(results)), class = "saqrmisc_parallel_failed", call = NULL))
  }
  invisible(results)
}

# `work` on every element of `jobs`, on `cores` processes where the system forks.
.bb_parallel <- function(jobs, work, cores) {
  if (cores > 1 && identical(.Platform$OS.type, "windows")) {
    warning(warningCondition("`cores` above 1 is not available on Windows; the work runs on one process",
                             class = "saqrmisc_serial", call = NULL))
    cores <- 1
  }
  if (cores == 1) return(lapply(jobs, work))
  done <- parallel::mclapply(jobs, work, mc.cores = cores, mc.set.seed = FALSE, mc.preschedule = FALSE)
  .bb_delivered(done)
  failed <- vapply(done, inherits, logical(1), what = "try-error")
  if (any(failed)) {
    stop(errorCondition(sprintf("%d of %d parallel tasks failed: %s", sum(failed), length(jobs),
                                conditionMessage(attr(done[[which(failed)[1L]]], "condition"))),
                        class = "saqrmisc_parallel_failed", call = NULL))
  }
  done
}

.bb_report_table <- function(x, what) {
  .bb_one_string(what, "what")
  if (!what %in% names(x)) {
    .bad_input(sprintf("the report has no table \"%s\"; summary() lists its tables", what))
  }
  unclass(x)[[what]]
}

#' @rdname biblio
#' @export
as.data.frame.saqr_biblio_report <- function(x, row.names = NULL, optional = FALSE, ..., what = "describe") {
  as.data.frame(.bb_report_table(x, what))
}

#' @rdname biblio
#' @export
summary.saqr_biblio_report <- function(object, ...) {
  tables <- unclass(object)
  about <- lapply(tables, attr, "biblio")
  data.frame(table = names(tables),
             result = vapply(about, `[[`, character(1), "kind"),
             what = vapply(about, `[[`, character(1), "what"),
             rows = vapply(tables, nrow, integer(1)),
             title = vapply(about, `[[`, character(1), "title"),
             stringsAsFactors = FALSE, row.names = NULL)
}

#' @rdname biblio
#' @export
print.saqr_biblio_report <- function(x, ...) {
  listed <- summary(x)
  cat(sprintf("Bibliometric description of %s papers: %d tables\n", format(attr(x, "papers"), big.mark = ","),
              nrow(listed)))
  print(data.frame(table = listed$table, rows = listed$rows, title = .bb_short(listed$title, 90L)),
        row.names = FALSE, right = FALSE)
  cat("One table: as.data.frame(x, what = \"<table>\"); its figure: plot(x, what = \"<table>\")\n")
  invisible(x)
}

#' @rdname biblio
#' @export
plot.saqr_biblio_report <- function(x, what = "describe", ...) {
  plot(.bb_report_table(x, what))
}

# ---- plots ---------------------------------------------------------------------

.bb_theme <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), plot.title.position = "plot",
                   legend.position = "none")
}

.bb_short <- function(text, width = 45L) {
  ifelse(nchar(text) > width, paste0(substr(text, 1L, width - 3L), "..."), text)
}

#' @rdname saqr_biblio
#' @export
plot.saqr_biblio <- function(x, ...) {
  about <- attr(x, "biblio")
  table <- as.data.frame(x)
  if (nrow(table) == 0L) .bad_input("this result has no rows to plot")
  draw <- switch(about$kind,
                 top = .bb_plot_top, countries = .bb_plot_countries, threshold = .bb_plot_threshold,
                 dominance = .bb_plot_dominance, dominance_factor = .bb_plot_factor, trend = .bb_plot_trend,
                 cited = .bb_plot_cited, describe = .bb_plot_describe, distribution = .bb_plot_distribution,
                 lotka = .bb_plot_lotka, bradford = .bb_plot_bradford, hindex = .bb_plot_hindex,
                 collaboration = .bb_plot_collaboration, growth = .bb_plot_growth)
  draw(table, about)
}

.bb_bars <- function(table, label, title, x_title) {
  table$label <- label
  # One bar per name within a period: the period is part of the key, not of the label.
  periodic <- "period" %in% names(table)
  # Keyed on the whole name: two names that shorten alike stay two bars.
  key <- paste(if (periodic) table$period else "", table$name, sep = "\r")
  table$key <- factor(key, levels = rev(unique(key)))
  width <- if (periodic) 32L else 45L
  bars <- ggplot2::ggplot(table, ggplot2::aes(x = .data$value, y = .data$key)) +
    ggplot2::geom_col(fill = .bb_palette[1L], width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = .data$label), hjust = -0.08, size = if (periodic) 2.8 else 3.4) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, if (periodic) 0.55 else 0.28)),
                                labels = \(v) format(v, big.mark = ",")) +
    ggplot2::scale_y_discrete(labels = \(k) .bb_short(sub("^.*\r", "", k), width)) +
    ggplot2::labs(title = title, x = x_title, y = NULL) +
    .bb_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  if (periodic) bars <- bars + ggplot2::facet_wrap(ggplot2::vars(.data$period), scales = "free")
  bars
}

# The rows a bar plot shows: the first 30, or every row of a table by period.
.bb_plotted <- function(table) if ("period" %in% names(table)) table else utils::head(table, 30L)

.bb_plot_top <- function(table, about) {
  shown <- .bb_plotted(table)
  shown$value <- shown$papers
  .bb_bars(shown, sprintf("%s (%.1f%%)", format(shown$papers, big.mark = ",", trim = TRUE), shown$percent_total),
           about$title, "Papers (share of all appearances)")
}

.bb_plot_countries <- function(table, about) {
  if ("period" %in% names(table)) {
    table$name <- table$country
    table$value <- table$papers
    return(.bb_bars(table, sprintf("%s (MCP %.0f%%)", format(table$papers, big.mark = ",", trim = TRUE),
                                   100 * table$mcp_ratio), about$title, "Papers"))
  }
  shown <- utils::head(table, 30L)
  shortened <- make.unique(.bb_short(shown$country))
  order_of <- rev(shortened)
  long <- data.frame(name = factor(rep(shortened, times = 2L), levels = order_of),
                     kind = factor(rep(c("Single country", "Multiple countries"), each = nrow(shown)),
                                   levels = c("Multiple countries", "Single country")),
                     papers = c(shown$scp, shown$mcp))
  totals <- data.frame(name = factor(shortened, levels = order_of), papers = shown$papers,
                       label = sprintf("%s (MCP %.0f%%)", format(shown$papers, big.mark = ",", trim = TRUE),
                                       100 * shown$mcp_ratio))
  ggplot2::ggplot(long, ggplot2::aes(x = .data$papers, y = .data$name)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$kind, linetype = .data$kind), colour = "#000000", linewidth = 0.3,
                      width = 0.7) +
    ggplot2::geom_text(data = totals, ggplot2::aes(label = .data$label), hjust = -0.08, size = 3.4) +
    ggplot2::scale_fill_manual(values = c("Single country" = .bb_palette[1L], "Multiple countries" = .bb_palette[2L])) +
    ggplot2::scale_linetype_manual(values = c("Single country" = "solid", "Multiple countries" = "dashed")) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.3)), labels = \(v) format(v, big.mark = ",")) +
    ggplot2::labs(title = about$title, x = "Papers", y = NULL, fill = NULL, linetype = NULL) +
    .bb_theme() +
    ggplot2::theme(legend.position = "top", panel.grid.major.y = ggplot2::element_blank())
}

.bb_plot_threshold <- function(table, about) {
  periodic <- "period" %in% names(table)
  long <- data.frame(min_papers = rep(table$min_papers, times = 2L),
                     series = rep(c("Share of entries", "Share of appearances"), each = nrow(table)),
                     percent = c(table$percent_entries, table$percent_total),
                     period = rep(if (periodic) table$period else "", times = 2L))
  ends <- long[long$min_papers == max(long$min_papers), ]
  lines <- ggplot2::ggplot(long, ggplot2::aes(x = .data$min_papers, y = .data$percent, colour = .data$series,
                                     linetype = .data$series, shape = .data$series)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::geom_text(data = ends, ggplot2::aes(label = .data$series), hjust = -0.08, size = 3.4) +
    ggplot2::scale_colour_manual(values = c("Share of entries" = .bb_palette[1L], "Share of appearances" = .bb_palette[4L])) +
    ggplot2::scale_x_log10(breaks = unique(table$min_papers), expand = ggplot2::expansion(mult = c(0.03, 0.35))) +
    ggplot2::scale_y_continuous(limits = c(0, 100), labels = \(v) paste0(v, "%")) +
    ggplot2::labs(title = about$title, x = "At least this many papers", y = NULL) +
    .bb_theme()
  if (periodic) lines <- lines + ggplot2::facet_wrap(ggplot2::vars(.data$period))
  lines
}

.bb_plot_dominance <- function(table, about) {
  curve <- about$curve
  periodic <- "period" %in% names(table)
  value <- if (periodic) NULL else stats::setNames(table$value, table$measure)
  equal <- data.frame(entries_share = c(0, 100), papers_share = c(0, 100))
  lorenz <- ggplot2::ggplot(curve, ggplot2::aes(x = .data$entries_share, y = .data$papers_share)) +
    ggplot2::geom_line(data = equal, linetype = "dashed", colour = .bb_palette[8L]) +
    ggplot2::geom_area(fill = .bb_palette[1L], alpha = 0.15) +
    ggplot2::geom_line(colour = .bb_palette[1L], linewidth = 0.9) +
    ggplot2::annotate("text", x = 48, y = 54, label = "Equal shares", angle = 40, size = 3.4, colour = "#555555") +
    ggplot2::annotate("text", x = 72, y = 12, label = "Observed", size = 3.4, colour = .bb_palette[1L]) +
    ggplot2::scale_x_continuous(labels = \(v) paste0(v, "%")) +
    ggplot2::scale_y_continuous(labels = \(v) paste0(v, "%")) +
    ggplot2::coord_equal() +
    ggplot2::labs(title = about$title,
                  subtitle = if (!periodic) {
                    sprintf("Gini %.3f; HHI %.4f; %s entries hold half the appearances", value[["gini"]],
                            value[["hhi"]], format(value[["entries_for_half"]], big.mark = ","))
                  },
                  x = "Entries, fewest papers first", y = "Appearances held") +
    .bb_theme()
  if (periodic) lorenz <- lorenz + ggplot2::facet_wrap(ggplot2::vars(.data$period))
  lorenz
}

.bb_plot_factor <- function(table, about) {
  table$name <- table$author
  table$value <- table$dominance_factor
  .bb_bars(table, sprintf("%.2f (%d of %d)", table$dominance_factor, table$first_authored, table$multi_authored),
           about$title, "Dominance factor (first-authored of multi-authored papers)")
}

.bb_plot_cited <- function(table, about) {
  shown <- .bb_plotted(table)
  shown$name <- make.unique(shown$paper)
  shown$value <- shown$citations
  .bb_bars(shown, sprintf("%s (%.1f per year)", format(shown$citations, big.mark = ",", trim = TRUE),
                          shown$citations_per_year), about$title, "Citations")
}

.bb_plot_describe <- function(table, about) {
  shown <- table[!is.na(table$percent), ]
  shown$name <- sub("^document_type: ", "", gsub("_", " ", shown$measure, fixed = TRUE))
  count <- shown$value
  shown$value <- shown$percent
  .bb_bars(shown, sprintf("%.1f%% (%s)", shown$percent, format(count, big.mark = ",", trim = TRUE)),
           about$title, "Percent of papers")
}

.bb_plot_trend <- function(table, about) {
  names_shown <- unique(table$name)
  shortened <- make.unique(.bb_short(names_shown, 30L))
  table$name <- factor(shortened[match(table$name, names_shown)], levels = shortened)
  base <- ggplot2::ggplot(table, ggplot2::aes(x = .data$year, y = .data$papers)) +
    ggplot2::scale_y_continuous(labels = \(v) format(v, big.mark = ",")) +
    ggplot2::labs(title = about$title, x = NULL, y = "Papers") +
    .bb_theme()
  if (length(names_shown) == 1L) {
    return(base + ggplot2::geom_line(colour = .bb_palette[1L], linewidth = 0.9) +
             ggplot2::geom_point(colour = .bb_palette[1L], size = 2))
  }
  if (length(names_shown) > 8L) {
    return(base + ggplot2::geom_line(colour = .bb_palette[1L], linewidth = 0.8) +
             ggplot2::facet_wrap(ggplot2::vars(.data$name)))
  }
  ends <- table[table$year == max(table$year), ]
  base +
    ggplot2::geom_line(ggplot2::aes(colour = .data$name, linetype = .data$name), linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$name, shape = .data$name), size = 2) +
    ggplot2::geom_text(data = ends, ggplot2::aes(label = .data$name, colour = .data$name), hjust = -0.05, size = 3.2) +
    ggplot2::scale_colour_manual(values = .bb_palette[seq_along(names_shown)]) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15, 3, 4, 8, 18, 1)[seq_along(names_shown)]) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.45)))
}

.bb_plot_distribution <- function(table, about) {
  # The long tail is cut at the 99th percentile so the bulk can be read.
  periodic <- "period" %in% names(table)
  shown <- table[table$cumulative_percent <= 99 | !duplicated(if (periodic) table$period else rep("", nrow(table))), ]
  spread <- ggplot2::ggplot(shown, ggplot2::aes(x = .data$value, y = .data$count)) +
    ggplot2::geom_col(fill = .bb_palette[1L], width = 0.9) +
    ggplot2::scale_y_continuous(labels = \(v) format(v, big.mark = ",")) +
    ggplot2::labs(title = about$title,
                  subtitle = sprintf("Values up to the 99th percentile (%s); %s of %s values shown",
                                     format(max(shown$value), big.mark = ","), nrow(shown), nrow(table)),
                  x = if (about$what == "citations") "Citations" else "Papers",
                  y = sprintf("Number of %s", about$unit)) +
    .bb_theme()
  if (periodic) spread <- spread + ggplot2::facet_wrap(ggplot2::vars(.data$period), scales = "free")
  spread
}

.bb_plot_lotka <- function(table, about) {
  long <- data.frame(papers_written = rep(table$papers_written, times = 3L),
                     series = factor(rep(c("Observed", "Lotka, beta = 2", "Fitted"), each = nrow(table)),
                                     levels = c("Observed", "Lotka, beta = 2", "Fitted")),
                     percent = 100 * c(table$proportion, table$theoretical, table$fitted))
  ends <- long[long$papers_written == min(long$papers_written), ]
  ggplot2::ggplot(long, ggplot2::aes(x = .data$papers_written, y = .data$percent, colour = .data$series,
                                     linetype = .data$series)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(data = long[long$series == "Observed", ], size = 1.8) +
    ggplot2::scale_colour_manual(values = c("Observed" = .bb_palette[9L], "Lotka, beta = 2" = .bb_palette[4L],
                                            "Fitted" = .bb_palette[1L])) +
    ggplot2::scale_linetype_manual(values = c("Observed" = "solid", "Lotka, beta = 2" = "dashed", "Fitted" = "dotdash")) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_y_log10(labels = \(v) paste0(format(v, scientific = FALSE, drop0trailing = TRUE), "%")) +
    ggplot2::labs(title = about$title, x = "Papers written (log scale)", y = "Authors (log scale)", colour = NULL,
                  linetype = NULL) +
    .bb_theme() +
    ggplot2::theme(legend.position = "top")
}

.bb_plot_bradford <- function(table, about) {
  zones <- about$tables$zones
  ends <- cumsum(zones$sources)
  bands <- data.frame(zone = zones$zone, from = c(1, ends[1:2] + 1), to = ends,
                      label = sprintf("%s\n%s sources\n%.0f%% of papers", zones$zone,
                                      format(zones$sources, big.mark = ","), zones$percent_papers),
                      stringsAsFactors = FALSE)
  # A zone without sources has no band to label.
  bands <- bands[zones$sources > 0L, ]
  table$fitted <- about$fitted
  ggplot2::ggplot(table, ggplot2::aes(x = .data$rank)) +
    ggplot2::geom_vline(xintercept = ends[1:2] + 0.5, linetype = "dotted", colour = .bb_palette[8L]) +
    ggplot2::geom_line(ggplot2::aes(y = .data$fitted), linetype = "dashed", colour = .bb_palette[4L], linewidth = 0.8) +
    ggplot2::geom_line(ggplot2::aes(y = .data$cumulative_papers), colour = .bb_palette[1L], linewidth = 0.9) +
    ggplot2::geom_text(data = bands, ggplot2::aes(x = sqrt(pmax(.data$from, 1) * .data$to), y = 0, label = .data$label),
                       vjust = -0.2, size = 3.2, lineheight = 0.9) +
    ggplot2::scale_x_log10(labels = \(v) format(v, big.mark = ",", scientific = FALSE)) +
    ggplot2::scale_y_continuous(labels = \(v) format(v, big.mark = ",")) +
    ggplot2::labs(title = about$title, subtitle = "Solid: observed. Dashed: fitted line on the log of the rank.",
                  x = "Source rank (log scale)", y = "Cumulative papers") +
    .bb_theme()
}

.bb_plot_hindex <- function(table, about) {
  shown <- .bb_plotted(table)
  shown$value <- shown$h_index
  .bb_bars(shown, sprintf("h %d, g %d (%s papers)", shown$h_index, shown$g_index,
                          format(shown$papers, big.mark = ",", trim = TRUE)), about$title, "h-index")
}

.bb_plot_collaboration <- function(table, about) {
  yearly <- table[table$period != "all", ]
  if (nrow(yearly) == 0L) {
    yearly <- table
  }
  long <- data.frame(year = rep(suppressWarnings(as.numeric(yearly$period)), times = 2L),
                     series = rep(c("Multi-authored papers", "Collaboration coefficient"), each = nrow(yearly)),
                     value = 100 * c(yearly$degree_of_collaboration, yearly$collaboration_coefficient))
  long$year[is.na(long$year)] <- 0
  ends <- long[long$year == max(long$year), ]
  ggplot2::ggplot(long, ggplot2::aes(x = .data$year, y = .data$value, colour = .data$series, linetype = .data$series,
                                     shape = .data$series)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(size = 2) +
    ggplot2::geom_text(data = ends, ggplot2::aes(label = .data$series), hjust = -0.05, size = 3.3) +
    ggplot2::scale_colour_manual(values = c("Multi-authored papers" = .bb_palette[1L],
                                            "Collaboration coefficient" = .bb_palette[4L])) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.4))) +
    ggplot2::scale_y_continuous(limits = c(0, 100), labels = \(v) paste0(v, "%")) +
    ggplot2::labs(title = about$title, x = NULL, y = NULL) +
    .bb_theme()
}

.bb_plot_growth <- function(table, about) {
  curve <- about$tables$fitted
  ggplot2::ggplot(curve, ggplot2::aes(x = .data$year)) +
    ggplot2::geom_col(ggplot2::aes(y = .data$papers), fill = .bb_palette[6L], width = 0.8) +
    ggplot2::geom_line(ggplot2::aes(y = .data$fitted), colour = .bb_palette[4L], linewidth = 0.9, linetype = "dashed") +
    ggplot2::scale_y_continuous(labels = \(v) format(v, big.mark = ",")) +
    ggplot2::labs(title = about$title, subtitle = "Bars: papers per year. Dashed line: fitted exponential growth.",
                  x = NULL, y = "Papers") +
    .bb_theme()
}
