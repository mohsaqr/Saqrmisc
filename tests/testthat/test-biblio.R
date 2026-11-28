# A corpus small enough to count by hand.
#   authors: KIM J on papers 1, 2, 3; LEE A on 1, 3; PARK S on 3; CHO M on 4  -> 7 appearances
#   sources: JOURNAL A on 1, 2, 4; JOURNAL B on 3
hand_papers <- function() {
  data.frame(
    SR = c("KIM J, 2020, A", "KIM J, 2020, A2", "LEE A, 2021, B", "CHO M, 2022, A"),
    AU = c("KIM J;LEE A", "KIM J", "LEE A;PARK S;KIM J", "CHO M"),
    SO = c("JOURNAL A", "JOURNAL A", "JOURNAL B", "JOURNAL A"),
    PY = c(2020, 2020, 2021, 2022),
    TC = c(30, 10, 4, 0),
    DE = c("CHATBOT; LEARNING", "CHATBOT", NA, "LEARNING; TUTORING"),
    DT = c("ARTICLE", "ARTICLE", "REVIEW", "ARTICLE"),
    AU_CO = c("FINLAND;SPAIN", "FINLAND", "SPAIN;SPAIN", "FINLAND"),
    AU1_CO = c("FINLAND", "FINLAND", "SPAIN", "FINLAND"),
    stringsAsFactors = FALSE
  )
}
plain <- function(x) as.data.frame(x)
fixture <- function() readRDS(test_path("fixtures", "biblio_bibliometrix.rds"))

# ---- hand-computed values ------------------------------------------------------

test_that("biblio_top counts appearances and gives the shares", {
  top <- plain(biblio_top(hand_papers(), what = "authors"))
  expect_named(top, c("rank", "name", "papers", "percent_papers", "percent_total", "cumulative_percent",
                      "papers_fractional"))
  expect_identical(top$name[1:2], c("KIM J", "LEE A"))
  expect_setequal(top$name[3:4], c("CHO M", "PARK S"))
  expect_identical(top$papers, c(3L, 2L, 1L, 1L))
  expect_identical(top$rank, c(1L, 2L, 3L, 3L))
  expect_equal(top$percent_papers, 100 * c(3, 2, 1, 1) / 4)
  expect_equal(top$percent_total, 100 * c(3, 2, 1, 1) / 7)
  expect_equal(top$cumulative_percent, 100 * c(3, 5, 6, 7) / 7)
  # KIM J: 1/2 + 1 + 1/3; LEE A: 1/2 + 1/3.
  expect_equal(top$papers_fractional[1:2], c(1 / 2 + 1 + 1 / 3, 1 / 2 + 1 / 3))
  sources <- plain(biblio_top(hand_papers()))
  expect_identical(sources$name, c("JOURNAL A", "JOURNAL B"))
  expect_identical(sources$papers, c(3L, 1L))
  expect_identical(nrow(plain(biblio_top(hand_papers(), what = "authors", n = 2))), 2L)
  expect_identical(nrow(plain(biblio_top(hand_papers(), what = "authors", n = Inf))), 4L)
})

test_that("biblio_threshold counts the entries at or above each threshold", {
  held <- plain(biblio_threshold(hand_papers(), what = "authors", min_papers = c(3, 1, 2, 4)))
  expect_identical(held$min_papers, c(1, 2, 3, 4))
  expect_identical(held$entries, c(4L, 2L, 1L, 0L))
  expect_equal(held$percent_entries, c(100, 50, 25, 0))
  expect_identical(held$papers, c(7, 5, 3, 0))
  expect_equal(held$percent_total, 100 * c(7, 5, 3, 0) / 7)
})

test_that("biblio_dominance gives the Gini, the Herfindahl index and the top shares", {
  # Sources 3 and 1: Gini = (2 * (1 * 1 + 2 * 3)) / (2 * 4) - 3 / 2 = 0.25; HHI = 0.75^2 + 0.25^2.
  measures <- plain(biblio_dominance(hand_papers(), top = c(0.5, 1)))
  value <- stats::setNames(measures$value, measures$measure)
  expect_identical(measures$measure, c("entries", "papers", "gini", "hhi", "effective_entries",
                                       "top_50_percent_share", "top_100_percent_share", "entries_for_half",
                                       "percent_entries_for_half"))
  expect_equal(value[["gini"]], 0.25)
  expect_equal(value[["hhi"]], 0.625)
  expect_equal(value[["effective_entries"]], 1.6)
  expect_equal(value[["top_50_percent_share"]], 75)
  expect_equal(value[["top_100_percent_share"]], 100)
  expect_equal(value[["entries_for_half"]], 1)
  expect_true(all(is.na(measures$conf_low)))
  # Equal counts: no concentration.
  even <- data.frame(SO = c("A", "B", "C", "D"))
  flat <- plain(biblio_dominance(even))
  expect_equal(flat$value[flat$measure == "gini"], 0)
  expect_equal(flat$value[flat$measure == "hhi"], 0.25)
})

test_that("a field without entries has counts of 0 and no concentration", {
  empty <- .bb_concentration(integer(), top = 0.1)
  expect_identical(unname(empty[c("entries", "papers")]), c(0, 0))
  expect_true(all(is.na(empty[setdiff(names(empty), c("entries", "papers"))])))
  measures <- plain(biblio_dominance(data.frame(DE = c(NA_character_, NA)), what = "keywords"))
  expect_true(all(is.na(subset(measures, !measure %in% c("entries", "papers"))$value)))
  expect_identical(nrow(plain(biblio_top(data.frame(DE = c(NA_character_, NA)), what = "keywords"))), 0L)
})

test_that("bootstrap draws without an entry are named and left out; a repeated record is not a second paper", {
  sparse <- data.frame(DE = c("A", NA))
  expect_warning(ranged <- plain(biblio_dominance(sparse, what = "keywords", boot = 30, seed = 5)),
                 class = "saqrmisc_boot_undefined")
  expect_equal(subset(ranged, measure == "hhi")$conf_low, 1)
  papers <- data.frame(SR = c("p", "q", "r", "s"), DE = c("A; B", "A", "B; C", "A"))
  repeated <- rbind(papers, papers[1, ])
  expect_identical(plain(biblio_dominance(repeated, what = "keywords", boot = 40, seed = 3)),
                   plain(biblio_dominance(papers, what = "keywords", boot = 40, seed = 3)))
})

test_that("counts beyond the integer range do not overflow", {
  measured <- .bb_concentration(c(2000000000L, 2000000000L, 1L), top = 0.5)
  expect_false(anyNA(measured))
  expect_equal(measured[["papers"]], 4000000001)
})

test_that("biblio_dominance_factor follows Kumar and Kumar", {
  # KIM J leads paper 1 of his multi-authored papers 1 and 3; LEE A leads paper 3 of 1 and 3.
  factor <- plain(biblio_dominance_factor(hand_papers()))
  expect_named(factor, c("author", "dominance_factor", "papers", "single_authored", "multi_authored",
                         "first_authored", "rank_papers", "rank_dominance"))
  expect_setequal(factor$author, c("KIM J", "LEE A"))
  kim <- subset(factor, author == "KIM J")
  expect_identical(c(kim$papers, kim$single_authored, kim$multi_authored, kim$first_authored), c(3L, 1L, 2L, 1L))
  expect_equal(kim$dominance_factor, 0.5)
  expect_equal(subset(factor, author == "LEE A")$dominance_factor, 0.5)
})

test_that("biblio_trend gives the annual production and the entries by year", {
  production <- plain(biblio_trend(hand_papers()))
  expect_identical(production$year, c(2020L, 2021L, 2022L))
  expect_identical(production$papers, c(2L, 1L, 1L))
  expect_equal(production$percent, c(50, 25, 25))
  by_source <- plain(biblio_trend(hand_papers(), what = "sources", n = 1))
  expect_identical(by_source$name, rep("JOURNAL A", 3L))
  expect_identical(by_source$papers, c(2L, 0L, 1L))
  expect_equal(by_source$percent, c(100, 0, 100))
  undated <- transform(hand_papers(), PY = c(2020, NA, 2021, 2022))
  expect_message(biblio_trend(undated), "1 papers without a year")
  # More rows than can be made are refused, not attempted.
  wide <- data.frame(PY = c(1, 1e9), SO = c("A", "B"))
  expect_error(biblio_trend(wide, what = "sources", n = Inf), class = "saqrmisc_bad_input")
  expect_error(biblio_trend(wide), class = "saqrmisc_bad_input")
})

test_that("years and citations stored as factors are read by their labels", {
  papers <- transform(hand_papers(), PY = factor(PY), TC = factor(TC))
  expect_identical(plain(suppressMessages(biblio_trend(papers))), plain(biblio_trend(hand_papers())))
  expect_identical(plain(biblio_cited(papers, current_year = 2026)), plain(biblio_cited(hand_papers(), current_year = 2026)))
  expect_identical(plain(biblio_top(papers, span = c(2021, 2022))), plain(biblio_top(hand_papers(), span = c(2021, 2022))))
  expect_identical(plain(biblio_top(papers, every = 10)), plain(biblio_top(hand_papers(), every = 10)))
})

test_that("biblio_cited orders by citations and normalises by the year", {
  cited <- plain(biblio_cited(hand_papers(), current_year = 2026))
  expect_identical(cited$citations, c(30, 10, 4, 0))
  expect_equal(cited$citations_per_year, c(30 / 7, 10 / 7, 4 / 6, 0))
  # 2020 has 30 and 10: mean 20.
  expect_equal(cited$normalized_citations[1:3], c(1.5, 0.5, 1))
})

test_that("biblio_countries splits single- and multiple-country papers", {
  countries <- plain(biblio_countries(hand_papers()))
  finland <- subset(countries, country == "FINLAND")
  # Finland leads papers 1, 2, 4; paper 1 has two countries.
  expect_identical(c(finland$papers, finland$scp, finland$mcp), c(3L, 2L, 1L))
  expect_equal(finland$mcp_ratio, 1 / 3)
  expect_equal(finland$citations, 40)
  expect_equal(finland$citations_per_paper, 40 / 3)
  # Paper 3 names Spain twice: one country.
  expect_identical(subset(countries, country == "SPAIN")$scp, 1L)
  expect_equal(sum(countries$share), 1)
})

test_that("biblio_describe gives the main information", {
  described <- plain(biblio_describe(hand_papers(), current_year = 2026))
  value <- stats::setNames(described$value, described$measure)
  expect_named(described, c("measure", "value", "percent"))
  expect_equal(value[["documents"]], 4)
  expect_equal(value[["sources"]], 2)
  expect_equal(value[["authors"]], 4)
  expect_equal(value[["author_appearances"]], 7)
  expect_equal(value[["single_authored_documents"]], 2)
  expect_equal(value[["coauthors_per_document"]], 7 / 4)
  expect_equal(value[["citations_per_document"]], 11)
  expect_equal(value[["author_keywords"]], 3)
  expect_equal(value[["international_coauthorships_percent"]], 25)
  # One paper in 2022 over two in 2020, across two years.
  expect_equal(value[["annual_growth_rate"]], round(((1 / 2)^(1 / 2) - 1) * 100, 2))
  expect_true(is.na(value[["references"]]))
  expect_equal(subset(described, measure == "single_authored_documents")$percent, 50)
  expect_equal(subset(described, measure == "document_type: REVIEW")$percent, 25)
  bare <- plain(biblio_describe(data.frame(SO = "A")))
  expect_true(is.na(subset(bare, measure == "authors")$value))
})

# ---- equivalence with bibliometrix ---------------------------------------------

test_that("the counts are those of bibliometrix::biblioAnalysis()", {
  reference <- fixture()
  fields <- c("sources", "authors", "institutions", "keywords", "keywords_plus", "countries", "document_types")
  for_field <- function(what) {
    ours <- plain(biblio_top(reference$M, what = what, n = Inf))
    theirs <- reference$expected[[what]]
    expect_setequal(ours$name, theirs$name)
    expect_identical(ours$papers[match(theirs$name, ours$name)], theirs$papers)
    expect_false(is.unsorted(rev(ours$papers)))
  }
  invisible(lapply(fields, for_field))
  authors <- plain(biblio_top(reference$M, what = "authors", n = Inf))
  fractional <- reference$expected$authors_fractional
  expect_equal(authors$papers_fractional[match(fractional$name, authors$name)], fractional$papers_fractional,
               tolerance = 1e-12)
})

test_that("the main information is that of bibliometrix's summary()", {
  reference <- fixture()
  described <- plain(biblio_describe(reference$M, current_year = reference$current_year))
  value <- stats::setNames(described$value, described$measure)
  main <- reference$expected$main
  expect_equal(value[names(main)], main, tolerance = 1e-12)
  types <- reference$expected$document_types
  expect_equal(unname(value[sprintf("document_type: %s", types$name)]), as.numeric(types$papers))
  production <- plain(biblio_trend(reference$M))
  expect_equal(production[c("year", "papers")], reference$expected$production, ignore_attr = TRUE)
})

test_that("the cited papers, countries and dominance factors are those of bibliometrix", {
  reference <- fixture()
  cited <- plain(biblio_cited(reference$M, n = Inf, current_year = reference$current_year))
  expect_identical(cited$citations, reference$expected$cited$citations)
  theirs <- reference$expected$cited
  expect_equal(cited$normalized_citations[match(theirs$doi, cited$doi)],
               theirs$normalized_citations[match(theirs$doi, theirs$doi)], tolerance = 1e-12)
  countries <- plain(biblio_countries(reference$M, n = Inf))
  country <- reference$expected$country
  shared <- c("papers", "share", "scp", "mcp", "mcp_ratio", "citations", "citations_per_paper")
  expect_setequal(countries$country, country$country)
  expect_equal(countries[match(country$country, countries$country), shared], country[shared],
               tolerance = 1e-12, ignore_attr = TRUE)
  theirs <- reference$expected$dominance
  ours <- plain(biblio_dominance_factor(reference$M, n = nrow(theirs)))
  expect_setequal(ours$author, theirs$author)
  expect_equal(ours[match(theirs$author, ours$author), names(theirs)], theirs, tolerance = 1e-12, ignore_attr = TRUE)
})

test_that("in one session the tables are bibliometrix's, order included", {
  skip_if_not_installed("bibliometrix")
  reference <- fixture()
  analysed <- bibliometrix::biblioAnalysis(reference$M)
  same_table <- function(what, theirs) {
    ours <- plain(biblio_top(reference$M, what = what, n = Inf))
    expect_identical(ours$name, names(theirs))
    expect_identical(ours$papers, as.vector(unclass(theirs)))
  }
  same_table("sources", analysed$Sources)
  same_table("authors", analysed$Authors)
  same_table("institutions", analysed$Affiliations)
  same_table("keywords", analysed$DE)
  same_table("countries", analysed$Countries)
})

# ---- laws, indices, collaboration, growth --------------------------------------

test_that("biblio_distribution gives the frequency of each count and its summary", {
  # Authors with 3, 2, 1, 1 papers.
  spread <- biblio_distribution(hand_papers())
  expect_identical(plain(spread)$value, c(1L, 2L, 3L))
  expect_identical(plain(spread)$count, c(2L, 1L, 1L))
  expect_equal(plain(spread)$percent, c(50, 25, 25))
  expect_equal(plain(spread)$cumulative_percent, c(50, 75, 100))
  statistics <- as.data.frame(spread, what = "summary")
  value <- stats::setNames(statistics$value, statistics$measure)
  expect_equal(value[c("n", "mean", "median", "max")], c(n = 4, mean = 7 / 4, median = 1.5, max = 3))
  cited <- plain(biblio_distribution(hand_papers(), what = "citations"))
  expect_identical(cited$value, c(0, 4, 10, 30))
  expect_message(biblio_distribution(transform(hand_papers(), TC = c(1, NA, 2, 3)), what = "citations"),
                 "1 papers without a citation count")
  expect_error(as.data.frame(spread, what = "nothing"), class = "saqrmisc_bad_input")
})

test_that("biblio_hindex follows Hirsch and Egghe", {
  # KIM J: 30, 10, 4 -> h = 3 (three papers with at least 3), g = 3 (44 >= 9, and only 3 papers).
  # LEE A: 30, 4 -> h = 2, g = 2.
  indices <- plain(biblio_hindex(hand_papers(), current_year = 2026))
  kim <- subset(indices, name == "KIM J")
  expect_identical(c(kim$h_index, kim$g_index), c(3L, 3L))
  expect_equal(c(kim$citations, kim$papers, kim$first_year), c(44, 3, 2020))
  expect_equal(kim$m_index, 3 / 7)
  lee <- subset(indices, name == "LEE A")
  expect_identical(c(lee$h_index, lee$g_index), c(2L, 2L))
  # CHO M has one uncited paper: kept, with index 0.
  expect_identical(subset(indices, name == "CHO M")$h_index, 0L)
  expect_identical(indices$name[1], "KIM J")
  sources <- plain(biblio_hindex(hand_papers(), what = "sources", current_year = 2026))
  # JOURNAL A: 30, 10, 0 -> h = 2.
  expect_identical(subset(sources, name == "JOURNAL A")$h_index, 2L)
})

test_that("the power-law exponent is found by maximum likelihood", {
  expect_equal(.bb_zeta(2), pi^2 / 6, tolerance = 1e-10)
  expect_equal(.bb_zeta(4), pi^4 / 90, tolerance = 1e-10)
  # Counts drawn from a discrete power law with exponent 2.5.
  set.seed(42)
  support <- seq_len(5000)
  drawn <- sample(support, 20000, replace = TRUE, prob = support^-2.5)
  fitted <- .bb_power_law(drawn, 0.95)
  expect_equal(fitted[["estimate"]], 2.5, tolerance = 0.02)
  expect_lt(fitted[["low"]], 2.5)
  expect_gt(fitted[["high"]], 2.5)
  # Invariant: the order of the counts does not matter.
  expect_equal(.bb_power_law(rev(drawn), 0.95), fitted)
  # Nearly every author with one paper: the exponent passes 20 and is still found.
  # One author with two papers among n: the maximum is near log2(n).
  steep <- .bb_power_law(c(2L, rep(1L, 2^22 - 1L)), 0.95)
  expect_equal(steep[["estimate"]], 22, tolerance = 0.01)
  expect_false(is.na(steep[["low"]]))
})

test_that("biblio_lotka gives the productivity table and both exponents", {
  law <- biblio_lotka(hand_papers())
  main <- plain(law)
  expect_identical(main$papers_written, c(1L, 2L, 3L))
  expect_identical(main$authors, c(2L, 1L, 1L))
  expect_equal(sum(main$theoretical), 1)
  expect_equal(sum(main$fitted), 1)
  fit <- as.data.frame(law, what = "fit")
  expect_named(fit, c("measure", "value", "conf_low", "conf_high"))
  expect_false(is.na(subset(fit, measure == "beta_mle")$conf_low))
  expect_error(biblio_lotka(data.frame(AU = c("A", "B"))), class = "saqrmisc_bad_input")
})

test_that("biblio_bradford cuts the sources into three zones", {
  papers <- data.frame(SO = c(rep("A", 6), rep("B", 3), "C", "D", "E"))
  core <- biblio_bradford(papers)
  main <- plain(core)
  expect_identical(main$papers, c(6, 3, 1, 1, 1))
  expect_identical(main$cumulative_papers, c(6, 9, 10, 11, 12))
  # A third of 12 papers is 4: no source stays under it, so the first alone is the core;
  # two thirds is 8: one source stays under it, so zone 2 ends at the second.
  expect_identical(main$zone, c("Zone 1", "Zone 2", "Zone 3", "Zone 3", "Zone 3"))
  zones <- as.data.frame(core, what = "zones")
  expect_identical(zones$sources, c(1L, 1L, 3L))
  expect_equal(zones$percent_papers, 100 * c(6, 3, 3) / 12)
  fit <- as.data.frame(core, what = "fit")
  expect_equal(subset(fit, measure == "multiplier")$value, (1 / 1 + 3 / 1) / 2)
  # A core that already holds two thirds of the papers stays the core.
  expect_identical(plain(biblio_bradford(data.frame(SO = c("A", "A", "A", "B"))))$zone, c("Zone 1", "Zone 3"))
  expect_error(biblio_bradford(data.frame(SO = "A")), class = "saqrmisc_bad_input")
})

test_that("biblio_collaboration gives the indicators in all and by year", {
  shared <- plain(biblio_collaboration(hand_papers()))
  all_years <- subset(shared, period == "all")
  # Papers with 2, 1, 3, 1 authors.
  expect_identical(c(all_years$papers, all_years$single_authored, all_years$multi_authored), c(4L, 2L, 2L))
  expect_equal(all_years$authors_per_paper, 7 / 4)
  expect_equal(all_years$degree_of_collaboration, 0.5)
  expect_equal(all_years$collaboration_coefficient, 1 - (1 / 2 + 1 + 1 / 3 + 1) / 4)
  # Four distinct authors: the coefficient times 4 / (4 - 1).
  expect_equal(all_years$modified_coefficient, (1 - (1 / 2 + 1 + 1 / 3 + 1) / 4) * 4 / 3)
  # Every author on every paper is full collaboration: the modified coefficient is 1.
  together <- plain(biblio_collaboration(data.frame(AU = rep("A;B;C", 2))))
  expect_equal(together$collaboration_coefficient, 2 / 3)
  expect_equal(together$modified_coefficient, 1)
  expect_true(is.na(plain(biblio_collaboration(data.frame(AU = c("A", "A"))))$modified_coefficient))
  # A missing author list is no author: left out, never a single-authored paper.
  expect_message(gapped <- plain(biblio_collaboration(data.frame(AU = c("A;B", "A", "B", NA)))), "1 papers without authors")
  expect_identical(c(gapped$papers, gapped$single_authored, gapped$multi_authored), c(3L, 2L, 1L))
  expect_gte(gapped$collaboration_index, 0)
  # Four authors, two of them lead the single-authored papers.
  expect_equal(all_years$collaboration_index, (4 - 2) / 2)
  expect_identical(shared$period, c("all", "2020", "2021", "2022"))
  expect_true(is.na(subset(shared, period == "2022")$collaboration_index))
  expect_identical(nrow(plain(biblio_collaboration(hand_papers(), year = NULL))), 1L)
})

test_that("the average annual growth rate is the mean of the yearly changes", {
  # 2, 4, 3, 6 papers: +100%, -25%, +100% -> mean 58.33.
  papers <- data.frame(PY = rep(2020:2023, times = c(2, 4, 3, 6)))
  average <- .bb_average_growth(.bb_per_year(papers$PY))
  expect_equal(average[["value"]], (100 - 25 + 100) / 3)
  expect_equal(average[["changes"]], 3)
  spread <- stats::qt(0.975, 2) * stats::sd(c(100, -25, 100)) / sqrt(3)
  expect_equal(c(average[["low"]], average[["high"]]), (100 - 25 + 100) / 3 + c(-spread, spread))
  measures <- plain(biblio_growth(papers))
  expect_equal(subset(measures, measure == "average_growth_percent")$value, (100 - 25 + 100) / 3)
  described <- plain(biblio_describe(papers))
  expect_equal(subset(described, measure == "average_annual_growth_rate")$value, (100 - 25 + 100) / 3)
  # A year without papers: the change out of it has no percentage and is left out.
  gapped <- .bb_average_growth(.bb_per_year(rep(c(2020, 2021, 2023, 2024), times = c(2, 4, 3, 6))))
  # 2 -> 4 (+100), 4 -> 0 (-100), 0 -> 3 (left out), 3 -> 6 (+100).
  expect_equal(gapped[["value"]], 100 / 3)
  expect_equal(gapped[["changes"]], 3)
  # Constant growth of 20% a year gives 20, whatever the level.
  steady <- rep(2010:2016, times = 1000 * 1.2^(0:6))
  expect_equal(.bb_average_growth(.bb_per_year(steady))[["value"]], 20, tolerance = 1e-3)
  expect_true(is.na(.bb_average_growth(.bb_per_year(c(2020, 2020)))[["value"]]))
  expect_identical(.bb_per_year(c(2020, 2022, 2022, NA)), c(1L, 0L, 2L))
})

test_that("biblio_growth recovers a known growth rate", {
  # Counts that grow by exactly 20% a year.
  years <- 2010:2024
  counts <- round(50 * 1.2^(years - 2010))
  grown <- biblio_growth(data.frame(PY = rep(years, times = counts)))
  measures <- plain(grown)
  rate <- subset(measures, measure == "growth_percent_per_year")
  expect_equal(rate$value, 20, tolerance = 0.01)
  expect_lt(rate$conf_low, 20)
  expect_gt(rate$conf_high, 20)
  expect_equal(subset(measures, measure == "doubling_time_years")$value, log(2) / log(1.2), tolerance = 0.01)
  curve <- as.data.frame(grown, what = "fitted")
  expect_identical(curve$papers, as.integer(counts))
  # Without the last year the fit covers one year fewer.
  expect_identical(nrow(as.data.frame(biblio_growth(data.frame(PY = rep(years, times = counts)), drop_last = TRUE),
                                      what = "fitted")), length(years) - 1L)
  # The average rate is taken over the same years as the fit: 1, 2, 0 papers -> +100% and -100%.
  trimmed <- biblio_growth(data.frame(PY = c(2020, 2021, 2021, 2023)), drop_last = TRUE)
  expect_identical(as.data.frame(trimmed, what = "fitted")$papers, c(1L, 2L, 0L))
  expect_equal(subset(plain(trimmed), measure == "average_growth_percent")$value, 0)
  # No growth: an interval that reaches no doubling at all.
  flat <- plain(biblio_growth(data.frame(PY = rep(2010:2019, each = 5))))
  expect_identical(subset(flat, measure == "doubling_time_years")$conf_high, Inf)
  expect_error(biblio_growth(data.frame(PY = c(2020, 2021))), class = "saqrmisc_bad_input")
})

test_that("the laws and indices are those of bibliometrix", {
  reference <- fixture()
  laws <- reference$expected$laws
  law <- biblio_lotka(reference$M)
  expect_equal(plain(law)[names(laws$lotka)], laws$lotka, tolerance = 1e-12, ignore_attr = TRUE)
  fit <- as.data.frame(law, what = "fit")
  expect_equal(stats::setNames(fit$value, fit$measure)[names(laws$lotka_fit)], laws$lotka_fit, tolerance = 1e-10)
  core <- biblio_bradford(reference$M)
  main <- plain(core)
  expect_setequal(main$source, laws$bradford$source)
  expect_equal(main$papers[match(laws$bradford$source, main$source)], laws$bradford$papers)
  expect_equal(main$cumulative_papers, laws$bradford$cumulative_papers)
  expect_identical(main$zone, laws$bradford$zone)
  fit <- as.data.frame(core, what = "fit")
  expect_equal(stats::setNames(fit$value, fit$measure), laws$bradford_fit, tolerance = 1e-10)
  for_index <- function(what, theirs) {
    ours <- plain(biblio_hindex(reference$M, what = what, n = Inf, current_year = reference$current_year))
    expect_true(all(theirs$name %in% ours$name))
    matched <- ours[match(theirs$name, ours$name), names(theirs)]
    expect_equal(as.list(matched), as.list(theirs), tolerance = 1e-12)
    # bibliometrix leaves out the entries without any citation; here they have index 0.
    expect_true(all(subset(ours, !name %in% theirs$name)$h_index == 0L))
  }
  for_index("authors", laws$hindex_authors)
  for_index("sources", laws$hindex_sources)
  shared <- plain(biblio_collaboration(reference$M))
  expect_equal(subset(shared, period == "all")$collaboration_index, laws$collaboration_index, tolerance = 1e-12)
  growth <- plain(biblio_growth(reference$M))
  expect_equal(subset(growth, measure == "cagr_percent")$value, reference$expected$main[["annual_growth_rate"]])
})

# ---- biblio(): everything at once ----------------------------------------------

test_that("biblio returns every table, each equal to its own verb", {
  reference <- fixture()
  expect_message(report <- biblio(subset(hand_papers(), select = -AU_CO), current_year = 2026), "1 table\\(s\\) left out")
  expect_s3_class(report, "saqr_biblio_report")
  full <- suppressMessages(biblio(reference$M, current_year = reference$current_year))
  listed <- summary(full)
  expect_named(listed, c("table", "result", "what", "rows", "title"))
  expect_true(all(c("describe", "production", "growth", "collaboration", "cited", "countries", "lotka", "bradford",
                    "dominance_factor", "hindex_authors", "hindex_sources", "distribution_citations", "top_sources",
                    "threshold_authors", "dominance_keywords", "distribution_institutions", "trend_countries") %in%
                    listed$table))
  expect_identical(as.data.frame(full),
                   plain(biblio_describe(reference$M, current_year = reference$current_year)))
  expect_identical(as.data.frame(full, what = "top_authors"), plain(biblio_top(reference$M, what = "authors")))
  expect_identical(as.data.frame(full, what = "threshold_keywords"),
                   plain(biblio_threshold(reference$M, what = "keywords")))
  expect_identical(as.data.frame(full, what = "dominance_sources"), plain(biblio_dominance(reference$M)))
  expect_identical(as.data.frame(full, what = "trend_sources"),
                   suppressMessages(plain(biblio_trend(reference$M, what = "sources"))))
  expect_identical(as.data.frame(full, what = "hindex_authors"),
                   plain(biblio_hindex(reference$M, current_year = reference$current_year)))
  only <- suppressMessages(biblio(reference$M, what = "sources", current_year = reference$current_year))
  expect_false(any(grepl("_authors$", setdiff(summary(only)$table, "hindex_authors"))))
  expect_output(print(full), "Bibliometric description of 401 papers")
  expect_s3_class(plot(full, what = "bradford"), "ggplot")
  expect_error(as.data.frame(full, what = "nothing"), class = "saqrmisc_bad_input")
  expect_error(biblio(reference$M, what = "nothing"), class = "saqrmisc_bad_input")
  expect_error(biblio(reference$M, cores = 0), class = "saqrmisc_bad_input")
  # A bad argument stops the report; it is not a table "left out".
  expect_error(biblio(reference$M, min_papers = 0), class = "saqrmisc_bad_input")
  expect_error(biblio(reference$M, top = 2), class = "saqrmisc_bad_input")
  expect_error(biblio(reference$M, every = Inf), class = "saqrmisc_bad_input")
  expect_error(.bb_delivered(list(1, NULL)), class = "saqrmisc_parallel_failed")
  skip_on_os("windows")
  two <- suppressMessages(biblio(reference$M, current_year = reference$current_year, cores = 2))
  expect_identical(lapply(two, as.data.frame), lapply(full, as.data.frame))
})

test_that("trends carry the rank within the year and the citations per paper", {
  followed <- plain(biblio_trend(hand_papers(), what = "authors", n = 2))
  kim <- subset(followed, name == "KIM J")
  # KIM J: 2020 papers 1 and 2 (30 and 10 citations), 2021 paper 3 (4), none in 2022.
  expect_identical(kim$papers, c(2L, 1L, 0L))
  expect_equal(kim$citations_per_paper, c(20, 4, NA))
  expect_identical(kim$rank, c(1L, 1L, NA))
  production <- plain(biblio_trend(hand_papers()))
  expect_equal(production$citations_per_paper, c(20, 4, 0))
})

# ---- span: a range of years -----------------------------------------------------

test_that("span gives the result of the same call on the papers of those years", {
  reference <- fixture()
  inside <- subset(reference$M, !is.na(PY) & PY >= 2015 & PY <= 2020)
  year_now <- reference$current_year
  expect_identical(plain(biblio_top(reference$M, what = "authors", span = c(2015, 2020))),
                   plain(biblio_top(inside, what = "authors")))
  expect_identical(plain(biblio_describe(reference$M, current_year = year_now, span = c(2015, 2020))),
                   plain(biblio_describe(inside, current_year = year_now)))
  expect_identical(plain(biblio_threshold(reference$M, span = c(2015, 2020))), plain(biblio_threshold(inside)))
  expect_identical(plain(biblio_dominance(reference$M, span = c(2015, 2020))), plain(biblio_dominance(inside)))
  expect_identical(plain(biblio_distribution(reference$M, span = c(2015, 2020))), plain(biblio_distribution(inside)))
  expect_identical(plain(biblio_dominance_factor(reference$M, span = c(2015, 2020))),
                   plain(biblio_dominance_factor(inside)))
  expect_identical(plain(biblio_cited(reference$M, current_year = year_now, span = c(2015, 2020))),
                   plain(biblio_cited(inside, current_year = year_now)))
  expect_identical(plain(biblio_countries(reference$M, span = c(2015, 2020))), plain(biblio_countries(inside)))
  expect_identical(plain(biblio_lotka(reference$M, span = c(2015, 2020))), plain(biblio_lotka(inside)))
  expect_identical(plain(biblio_bradford(reference$M, span = c(2015, 2020))), plain(biblio_bradford(inside)))
  expect_identical(plain(biblio_hindex(reference$M, current_year = year_now, span = c(2015, 2020))),
                   plain(biblio_hindex(inside, current_year = year_now)))
  expect_identical(plain(biblio_collaboration(reference$M, span = c(2015, 2020))), plain(biblio_collaboration(inside)))
  expect_identical(plain(biblio_growth(reference$M, span = c(2015, 2020))), plain(biblio_growth(inside)))
  expect_identical(range(plain(biblio_trend(reference$M, span = c(2015, 2020)))$year), c(2015L, 2020L))
  report <- suppressMessages(biblio(reference$M, current_year = year_now, span = c(2015, 2020)))
  expect_identical(as.data.frame(report, what = "top_keywords"), plain(biblio_top(inside, what = "keywords")))
  expect_output(print(report), sprintf("%d papers", nrow(inside)))
  # An open end, and the whole range, change nothing they should not.
  expect_identical(range(plain(biblio_trend(reference$M, span = c(2020, NA)))$year), c(2020L, 2025L))
  dated <- subset(reference$M, !is.na(PY))
  expect_identical(plain(biblio_top(reference$M, span = c(NA, NA))), plain(biblio_top(dated)))
  expect_error(biblio_top(reference$M, span = 2015), class = "saqrmisc_bad_input")
  expect_error(biblio_top(reference$M, span = c(2020, 2015)), class = "saqrmisc_bad_input")
  expect_error(biblio_top(reference$M, span = c("2015", "2020")), class = "saqrmisc_bad_input")
  expect_error(biblio_top(reference$M, span = c(1900, 1950)), class = "saqrmisc_bad_input")
  expect_error(biblio_top(data.frame(SO = "A"), span = c(2015, 2020)), class = "saqrmisc_bad_input")
})

# ---- every: one table per period ------------------------------------------------

test_that("every gives each period the result of the same call on its papers", {
  reference <- fixture()
  year_now <- reference$current_year
  decade <- subset(reference$M, !is.na(PY) & PY >= 2010 & PY <= 2019)
  of_decade <- function(result) {
    one <- subset(plain(result), period == "2010-2019", select = -period)
    rownames(one) <- NULL
    one
  }
  by_decade <- biblio_top(reference$M, what = "authors", n = 5, every = 10)
  expect_identical(names(plain(by_decade))[1], "period")
  expect_identical(unique(plain(by_decade)$period), c("2000-2009", "2010-2019", "2020-2029"))
  expect_identical(of_decade(by_decade), plain(biblio_top(decade, what = "authors", n = 5)))
  expect_identical(of_decade(biblio_describe(reference$M, current_year = year_now, every = 10)),
                   plain(biblio_describe(decade, current_year = year_now)))
  expect_identical(of_decade(biblio_threshold(reference$M, every = 10)), plain(biblio_threshold(decade)))
  expect_identical(of_decade(biblio_dominance(reference$M, every = 10)), plain(biblio_dominance(decade)))
  expect_identical(of_decade(biblio_distribution(reference$M, every = 10)), plain(biblio_distribution(decade)))
  expect_identical(of_decade(biblio_cited(reference$M, n = 5, current_year = year_now, every = 10)),
                   plain(biblio_cited(decade, n = 5, current_year = year_now)))
  expect_identical(of_decade(biblio_countries(reference$M, n = 5, every = 10)), plain(biblio_countries(decade, n = 5)))
  expect_identical(of_decade(biblio_hindex(reference$M, n = 5, current_year = year_now, every = 10)),
                   plain(biblio_hindex(decade, n = 5, current_year = year_now)))
  expect_identical(of_decade(biblio_dominance_factor(reference$M, n = 5, every = 10)),
                   plain(biblio_dominance_factor(decade, n = 5)))
  # The second tables are stacked by period too.
  statistics <- as.data.frame(biblio_distribution(reference$M, every = 10), what = "summary")
  expect_identical(names(statistics), c("period", "measure", "value"))
  # Periods of 5 years start at multiples of 5; of 1 year they are the years.
  expect_true(all(c("2010-2014", "2015-2019") %in% plain(biblio_top(reference$M, n = 1, every = 5))$period))
  expect_identical(plain(biblio_top(reference$M, n = 1, every = 1, span = c(2019, 2020)))$period, c("2019", "2020"))
  # Invariant: the periods together hold every dated paper.
  dated <- sum(!is.na(reference$M$PY))
  documents <- subset(plain(biblio_describe(reference$M, every = 10, references = FALSE)), measure == "documents")
  expect_equal(sum(documents$value), dated)
  report <- suppressMessages(biblio(reference$M, what = "sources", current_year = year_now, every = 10))
  expect_true(all(c("periods_describe", "periods_top_sources") %in% summary(report)$table))
  expect_identical(as.data.frame(report, what = "periods_top_sources"),
                   plain(biblio_top(reference$M, what = "sources", every = 10)))
  periodic <- list(by_decade, biblio_describe(reference$M, every = 10, references = FALSE),
                   biblio_threshold(reference$M, every = 10), biblio_dominance(reference$M, every = 10),
                   biblio_distribution(reference$M, every = 10), biblio_countries(reference$M, n = 3, every = 10),
                   biblio_cited(reference$M, n = 3, every = 10), biblio_hindex(reference$M, n = 3, every = 10))
  invisible(lapply(periodic, function(result) expect_s3_class(plot(result), "ggplot")))
  # Periods in which a table is empty keep its columns.
  none <- biblio_dominance_factor(data.frame(PY = c(2020, 2021), AU = c("A", "B")), every = 1)
  expect_identical(nrow(plain(none)), 0L)
  expect_identical(names(plain(none))[1:2], c("period", "author"))
  expect_error(plot(none), class = "saqrmisc_bad_input")
  expect_error(biblio_top(reference$M, every = Inf), class = "saqrmisc_bad_input")
  expect_error(biblio_top(reference$M, every = 0), class = "saqrmisc_bad_input")
  expect_error(biblio_top(reference$M, every = 2.5), class = "saqrmisc_bad_input")
  expect_error(biblio_top(data.frame(SO = "A"), every = 10), class = "saqrmisc_bad_input")
})

# ---- invariants ----------------------------------------------------------------

test_that("the order of the papers changes nothing, and the shares add up", {
  reference <- fixture()
  set.seed(11)
  shuffled <- reference$M[sample(nrow(reference$M)), ]
  # Keywords and countries are counted over distinct SR, and which copy of a
  # repeated record is kept depends on the order: compare the fields that are not.
  for_field <- function(what) {
    expect_identical(plain(biblio_top(shuffled, what = what, n = Inf)),
                     plain(biblio_top(reference$M, what = what, n = Inf)))
  }
  invisible(lapply(c("sources", "institutions", "document_types"), for_field))
  expect_equal(plain(biblio_dominance(shuffled, what = "authors")), plain(biblio_dominance(reference$M, what = "authors")))
  all_authors <- plain(biblio_top(reference$M, what = "authors", n = Inf))
  expect_equal(sum(all_authors$percent_total), 100)
  expect_equal(all_authors$cumulative_percent[nrow(all_authors)], 100)
  expect_equal(sum(all_authors$papers_fractional), nrow(reference$M))
  thresholds <- plain(biblio_threshold(reference$M, what = "keywords"))
  expect_false(is.unsorted(rev(thresholds$entries)))
  expect_false(is.unsorted(rev(thresholds$papers)))
  expect_equal(thresholds$percent_total[1], 100)
})

test_that("the concentration measures stay in their range and do not depend on the scale", {
  set.seed(3)
  counts <- rgeom(500, 0.05) + 1L
  measured <- .bb_concentration(counts, top = c(0.01, 0.1))
  expect_gte(measured[["gini"]], 0)
  expect_lt(measured[["gini"]], 1)
  expect_gte(measured[["hhi"]], 1 / 500)
  expect_lte(measured[["hhi"]], 1)
  tripled <- .bb_concentration(counts * 3L, top = c(0.01, 0.1))
  expect_equal(tripled[c("gini", "hhi", "top_1_percent_share")], measured[c("gini", "hhi", "top_1_percent_share")])
  expect_equal(.bb_concentration(rev(counts), top = c(0.01, 0.1)), measured)
})

test_that("bootstrap intervals repeat with a seed, on one process or two, and leave the generator alone", {
  reference <- fixture()
  set.seed(99)
  before <- .Random.seed
  once <- plain(biblio_dominance(reference$M, what = "authors", boot = 30, seed = 5))
  expect_identical(.Random.seed, before)
  expect_identical(RNGkind()[1], "Mersenne-Twister")
  expect_identical(plain(biblio_dominance(reference$M, what = "authors", boot = 30, seed = 5)), once)
  expect_false(identical(plain(biblio_dominance(reference$M, what = "authors", boot = 30, seed = 6)), once))
  ranged <- subset(once, !is.na(conf_low))
  expect_setequal(ranged$measure, c("hhi", "effective_entries", "entries_for_half"))
  expect_true(all(ranged$conf_low <= ranged$conf_high))
  skip_on_os("windows")
  expect_identical(plain(biblio_dominance(reference$M, what = "authors", boot = 30, seed = 5, cores = 2)), once)
})

# ---- result object -------------------------------------------------------------

test_that("the result is a tidy data frame with print, summary and plot", {
  top <- biblio_top(hand_papers(), what = "authors")
  expect_s3_class(top, "saqr_biblio")
  expect_identical(class(plain(top)), "data.frame")
  expect_null(attr(plain(top), "biblio"))
  expect_output(print(top), "Top authors: 4 of 4, 7 appearances in 4 papers")
  expect_output(print(top, n = 2), "2 more rows")
  expect_output(print(biblio_describe(hand_papers(), current_year = 2026)), "Main information: 4 papers")
  described <- summary(top)
  expect_identical(c(described$result, described$what, as.character(described$rows)), c("top", "authors", "4"))
  results <- list(top, biblio_threshold(hand_papers()), biblio_dominance(hand_papers()),
                  biblio_dominance_factor(hand_papers()), biblio_trend(hand_papers()),
                  biblio_trend(hand_papers(), what = "authors", n = 3), biblio_cited(hand_papers()),
                  biblio_countries(hand_papers()), biblio_describe(hand_papers()),
                  biblio_distribution(hand_papers()), biblio_distribution(hand_papers(), what = "citations"),
                  biblio_lotka(hand_papers()), biblio_bradford(hand_papers()), biblio_hindex(hand_papers()),
                  biblio_collaboration(hand_papers()), biblio_growth(hand_papers()))
  invisible(lapply(results, function(result) expect_s3_class(plot(result), "ggplot")))
  # Two names that shorten to the same label are still two bars.
  alike <- data.frame(PY = 2020, SO = paste0(strrep("A", 50), c("1", "2")))
  expect_identical(length(unique(plot(biblio_top(alike))$data$key)), 2L)
  expect_identical(length(unique(plot(biblio_top(alike, every = 10))$data$key)), 2L)
  expect_s3_class(plot(biblio_trend(alike, what = "sources")), "ggplot")
})

# ---- errors --------------------------------------------------------------------

test_that("bad input is refused by class", {
  papers <- hand_papers()
  expect_error(biblio_top(list(a = 1)), class = "saqrmisc_bad_input")
  expect_error(biblio_top(papers[0, ]), class = "saqrmisc_bad_input")
  expect_error(biblio_top(papers, what = "institutions"), class = "saqrmisc_bad_input")
  expect_error(biblio_top(papers, column = "NOPE"), class = "saqrmisc_bad_input")
  expect_error(biblio_top(papers, n = 0), class = "saqrmisc_bad_input")
  expect_error(biblio_top(papers, n = 2.5), class = "saqrmisc_bad_input")
  expect_error(biblio_top(papers, sep = ""), class = "saqrmisc_bad_input")
  expect_error(biblio_threshold(papers, min_papers = c(1, 0)), class = "saqrmisc_bad_input")
  expect_error(biblio_threshold(papers, min_papers = 1.5), class = "saqrmisc_bad_input")
  expect_error(biblio_dominance(papers, top = c(0.1, 1.2)), class = "saqrmisc_bad_input")
  expect_error(biblio_dominance(papers, boot = -1), class = "saqrmisc_bad_input")
  expect_error(biblio_dominance(papers, boot = 5, conf_level = 1), class = "saqrmisc_bad_input")
  expect_error(biblio_dominance(papers, cores = 0), class = "saqrmisc_bad_input")
  expect_error(biblio_trend(subset(papers, select = -PY)), class = "saqrmisc_bad_input")
  expect_error(biblio_trend(transform(papers, PY = NA)), class = "saqrmisc_bad_input")
  expect_error(biblio_cited(subset(papers, select = -SR)), class = "saqrmisc_bad_input")
  expect_error(biblio_countries(subset(papers, select = -AU_CO)), class = "saqrmisc_bad_input")
  expect_error(biblio_describe(papers, references = NA), class = "saqrmisc_bad_input")
  expect_error(biblio_top(papers, what = "nothing"))
})
