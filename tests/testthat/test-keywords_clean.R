kc <- function(...) suppressMessages(keywords_clean(...))
kw_of <- function(cleaned, field = "DE") cleaned[[field]]
split_kw <- function(x) lapply(strsplit(x, ";", fixed = TRUE), \(k) sort(trimws(k)))

# ---- confirmed --------------------------------------------------------------

test_that("the result is the data frame, and papers with nothing to change keep their text", {
  papers <- data.frame(TI = c("a", "b", "c"),
                       DE = c("CHATBOT;  AGENT", "CHAT-BOTS; AGENT", "E-LEARNING ;USABILITY"))
  cleaned <- kc(papers, output = "minimal")
  expect_s3_class(cleaned, "data.frame")
  expect_identical(names(cleaned), names(papers))
  # The default is output = "all": the same cleaning, the original kept beside it.
  by_default <- kc(papers)
  expect_identical(by_default, kc(papers, output = "all"))
  expect_identical(by_default$DE_ORIGINAL, papers$DE)
  expect_identical(by_default[names(papers)], cleaned)
  merged <- suppressMessages(keywords_merge(papers, decisions = data.frame(name = "A", keyword = "B", merge = "yes")))
  expect_identical(merged$DE_ORIGINAL, papers$DE)
  expect_identical(cleaned$TI, papers$TI)
  # CHATBOT and CHAT-BOTS tie on papers: the shorter wins, so paper 1 is untouched.
  expect_identical(kw_of(cleaned), c("CHATBOT;  AGENT", "CHATBOT; AGENT", "E-LEARNING ;USABILITY"))
})

test_that("a replacement term is replaced wherever it sits in the list", {
  # bibliometrix writes ";  " after the first keyword; the old code then
  # missed every keyword from the third position on.
  papers <- data.frame(DE = c("CHATBOT;  AGENT;  ARTIFICIAL INTELLIGENCE",
                              "ARTIFICIAL INTELLIGENCE",
                              "ARTIFICIAL INTELLIGENCE; CHATBOT"))
  cleaned <- kc(papers, replace = data.frame(OLD = "ARTIFICIAL INTELLIGENCE", NEW = "AI"))
  expect_equal(kw_of(cleaned), c("CHATBOT; AGENT; AI", "AI", "AI; CHATBOT"))
})

test_that("case and separator spacing do not change the keywords", {
  a <- kc(data.frame(DE = "Chatbot;  E-Learning;  Usability"))
  b <- kc(data.frame(DE = "CHATBOT;E-LEARNING ; USABILITY"))
  expect_equal(kw_of(a), "CHATBOT; E-LEARNING; USABILITY")
  expect_equal(split_kw(kw_of(a)), split_kw(kw_of(b)))
  expect_equal(kw_of(b), "CHATBOT;E-LEARNING ; USABILITY")
})

test_that("regex characters in terms are taken literally", {
  papers <- data.frame(DE = c("C++; WEB 2.0", "CXX; WEB 230"))
  cleaned <- kc(papers, replace = data.frame(OLD = c("C++", "WEB 2.0"), NEW = c("CPLUSPLUS", "WEB2")))
  expect_equal(kw_of(cleaned), c("CPLUSPLUS; WEB2", "CXX; WEB 230"))
})

test_that("replacement chains resolve in any row order; a loop is broken by the later row", {
  papers <- data.frame(DE = "A TERM; B TERM")
  chain <- data.frame(OLD = c("B TERM", "A TERM"), NEW = c("C TERM", "B TERM"))
  expect_equal(kw_of(kc(papers, replace = chain)), "C TERM")
  loop <- data.frame(OLD = c("A TERM", "B TERM"), NEW = c("B TERM", "A TERM"))
  expect_warning(cleaned <- kc(papers, replace = loop), class = "saqrmisc_replace_conflict")
  expect_equal(kw_of(cleaned), "A TERM")
})

test_that("a list of thesauri applies in order, so a later table corrects an earlier one", {
  papers <- data.frame(DE = c("NATURAL LANGUAGE PROCESSING", "NLP; NATURAL LANGUAGE"))
  first <- data.frame(OLD = c("NATURAL LANGUAGE PROCESSING", "NATURAL LANGUAGE"), NEW = c("NLP", "NLP"))
  second <- data.frame(OLD = "NLP", NEW = "NATURAL LANGUAGE PROCESSING")
  cleaned <- kc(papers, replace = list(first, second))
  expect_equal(kw_of(cleaned), c("NATURAL LANGUAGE PROCESSING", "NATURAL LANGUAGE PROCESSING"))
  expect_warning(combined <- kc(papers, replace = rbind(first, second)), class = "saqrmisc_replace_conflict")
  expect_equal(kw_of(combined), kw_of(cleaned))
})

test_that("bracketed NEW terms are cleaned like the data, so keep-as-is rows stay identities", {
  papers <- data.frame(DE = "TEXT-TO-SPEECH (TTS)")
  table <- data.frame(OLD = c("TEXT-TO-SPEECH (TTS)", "TEXT-TO-SPEECH"),
                      NEW = c("TEXT-TO-SPEECH (TTS)", "TEXT TO SPEECH"))
  expect_no_warning(cleaned <- kc(papers, replace = table))
  expect_equal(kw_of(cleaned), "TEXT TO SPEECH")
})

test_that("conflicting replacement rows warn and the later row wins", {
  papers <- data.frame(DE = "VIRTUAL AGENTS")
  conflict <- data.frame(OLD = c("VIRTUAL AGENTS", "VIRTUAL AGENTS"), NEW = c("VIRTUAL ASSISTANT", "VIRTUAL AGENT"))
  expect_warning(cleaned <- kc(papers, replace = conflict), class = "saqrmisc_replace_conflict")
  expect_equal(kw_of(cleaned), "VIRTUAL AGENT")
})

test_that("spelling variants merge, preferring a replacement target, then the most used form", {
  papers <- data.frame(DE = c("CHAT BOT; ROBOTS", "CHAT-BOTS; ROBOT", "CHATBOTS; ROBOTS", "CHATBOTS"))
  expect_equal(kw_of(kc(papers)), c("CHATBOTS; ROBOTS", "CHATBOTS; ROBOTS", "CHATBOTS; ROBOTS", "CHATBOTS"))
  preferred <- kc(papers, replace = data.frame(OLD = "CHAT BOT", NEW = "CHATBOT"))
  expect_equal(kw_of(preferred), c("CHATBOT; ROBOTS", "CHATBOT; ROBOTS", "CHATBOT; ROBOTS", "CHATBOT"))
  # With every form in one paper, the shortest wins.
  tied <- kc(data.frame(DE = c("CHAT BOT", "CHATBOTS", "CHATBOT")))
  expect_equal(unique(kw_of(tied)), "CHATBOT")
})

test_that("merging keeps word order and leaves distinct terms apart", {
  papers <- data.frame(DE = c("WEB 2.0; STATUS; ANALYSIS; 聊天机器人; TEXT TO SPEECH",
                              "WEB 3.0; STATU; ANALYSI; 教育; SPEECH TO TEXT"))
  expect_identical(kw_of(kc(papers)), papers$DE)
})

test_that("brackets: plural markers and acronyms go, other text is kept; acronyms are not expanded", {
  papers <- data.frame(DE = c("VOICE ASSISTANT(S); NATURAL LANGUAGE PROCESSING(NLP)",
                              "B-RNN (BI-DIRECTIONAL RECURRENT NEURAL NETWORK); NLP",
                              "LEARNING (ARTIFICIAL INTELLIGENCE)"))
  expect_equal(kw_of(kc(papers)), c("VOICE ASSISTANT; NATURAL LANGUAGE PROCESSING",
                                    "BI-DIRECTIONAL RECURRENT NEURAL NETWORK; NLP",
                                    "LEARNING ARTIFICIAL INTELLIGENCE"))
})

test_that("nothing is ever deleted; each keyword appears once per paper", {
  papers <- data.frame(DE = c("CHATBOT; SURVEY; CHATBOTS", "SURVEYS", NA, ".; CHATBOT"))
  expect_equal(kw_of(kc(papers)), c("CHATBOT; SURVEY", "SURVEY", NA, ".; CHATBOT"))
  expect_error(kc(papers, drop = "SURVEY"))
})

test_that("several columns are cleaned and other columns are untouched", {
  papers <- data.frame(id = 1:2, DE = c("CHATBOTS", "CHATBOT"),
                       ID = c("HUMAN COMPUTER INTERACTION", "HUMAN-COMPUTER INTERACTION"), TI = c("One", "Two"))
  out <- kc(papers, columns = c("DE", "ID"))
  expect_equal(out$TI, papers$TI)
  expect_equal(length(unique(out$DE)), 1L)
  expect_equal(length(unique(out$ID)), 1L)
})

test_that("the result does not depend on the order of the papers", {
  papers <- data.frame(id = 1:5, DE = c("CHAT BOT; AI", "CHATBOTS", "CHATBOT; E-LEARNING",
                                        "ELEARNING; CHAT-BOT", "E LEARNING"))
  a <- kc(papers)
  b <- kc(do.call(rbind, rev(split(papers, papers$id))))
  both <- merge(a, b, by = "id")
  expect_identical(both$DE.x, both$DE.y)
})

test_that("cleaning twice changes nothing more", {
  papers <- data.frame(DE = c("CHAT BOT; AI", "CHATBOTS; E-LEARNING", "Chatbot; E LEARNING (EL)", NA))
  once <- kc(papers)
  expect_identical(kc(once)$DE, once$DE)
})

test_that("the message counts forms, keywords and changed papers", {
  papers <- data.frame(DE = c("CHAT BOT; AI", "CHATBOTS; SURVEY", "CHATBOT"))
  expect_message(keywords_clean(papers), "DE: 5 written forms became 3 keywords; 2 papers changed")
  expect_message(keywords_clean(data.frame(DE = "CHATBOT; AGENT")), "0 papers changed")
})

test_that("output = 'all' adds the original columns, kept on a second run", {
  papers <- data.frame(DE = c("CHAT BOT", "CHATBOTS"), ID = c("X", "Y"))
  out <- kc(papers, columns = c("DE", "ID"), output = "all")
  expect_identical(setdiff(names(out), names(papers)), c("DE_ORIGINAL", "ID_ORIGINAL"))
  expect_identical(out$DE_ORIGINAL, papers$DE)
  again <- kc(transform(out, DE = "OTHER"), output = "all")
  expect_identical(again$DE_ORIGINAL, papers$DE)
})

test_that("replace takes .csv and .xlsx files, applied in the order given", {
  papers <- data.frame(DE = c("NATURAL LANGUAGE PROCESSING", "NLP; NATURAL LANGUAGE"))
  first <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(OLD = c("NATURAL LANGUAGE PROCESSING", "NATURAL LANGUAGE"), NEW = c("NLP", "NLP")),
                   first, row.names = FALSE)
  second <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(OLD = "NLP", NEW = "NATURAL LANGUAGE PROCESSING"), second, row.names = FALSE)
  from_files <- kc(papers, replace = c(first, second))
  expect_equal(kw_of(from_files), c("NATURAL LANGUAGE PROCESSING", "NATURAL LANGUAGE PROCESSING"))
  expect_equal(kw_of(kc(papers, replace = first)), c("NLP", "NLP"))

  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  workbook <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(data.frame(OLD = "NLP", NEW = "NATURAL LANGUAGE PROCESSING"), workbook)
  expect_equal(kw_of(kc(papers, replace = list(first, workbook))), kw_of(from_files))
})

test_that("a bad replace file raises saqrmisc_bad_input", {
  papers <- data.frame(DE = "CHATBOT")
  expect_error(kc(papers, replace = "no-such-table.csv"), class = "saqrmisc_bad_input")
  text_file <- tempfile(fileext = ".txt")
  writeLines("OLD,NEW", text_file)
  expect_error(kc(papers, replace = text_file), class = "saqrmisc_bad_input")
  no_columns <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(from = "A", to = "B"), no_columns, row.names = FALSE)
  expect_error(kc(papers, replace = no_columns), class = "saqrmisc_bad_input")
})

test_that("bad input raises saqrmisc_bad_input", {
  papers <- data.frame(DE = "CHATBOT", N = 1)
  expect_error(kc(list()), class = "saqrmisc_bad_input")
  expect_error(kc(papers, columns = "XX"), class = "saqrmisc_bad_input")
  expect_error(kc(papers, columns = "N"), class = "saqrmisc_bad_input")
  expect_error(kc(papers, replace = data.frame(from = "A", to = "B")), class = "saqrmisc_bad_input")
  expect_error(kc(papers, min_papers = 0), class = "saqrmisc_bad_input")
  expect_error(kc(papers, min_papers = c(2, 3)), class = "saqrmisc_bad_input")
  expect_error(kc(papers, decisions = "d.csv"), class = "saqrmisc_bad_input")
  expect_error(kc(papers, level = "all"), class = "saqrmisc_bad_input")
  expect_error(kc(papers, level = "all", decisions = "d.txt"), class = "saqrmisc_bad_input")
})

# ---- the vectorised helpers -------------------------------------------------

test_that("the vectorised key equals the per-term key it replaced", {
  per_term <- function(x) {
    words <- strsplit(gsub("['`’]", "", toupper(x)), "[^[:alnum:]]+")
    vapply(seq_along(words), \(i) {
      w <- words[[i]]
      w <- w[nzchar(w)]
      if (length(w) == 0L) return(paste0("\r", x[i]))
      folded <- iconv(w, "UTF-8", "ASCII//TRANSLIT")
      ok <- !is.na(folded) & !grepl("?", folded, fixed = TRUE)
      w[ok] <- gsub("[^A-Z0-9]", "", toupper(folded[ok]))
      paste(.kw_singular(w), collapse = "")
    }, character(1))
  }
  terms <- c("CHAT-BOTS", "Self-Esteem", "DÉPRESSION", "WEB 2.0", "聊天机器人", "---", "", "STUDIES OF CLASSES",
             "CHILDREN'S", "TEXT TO SPEECH", "ANALYSIS", "NA")
  expect_identical(.kw_key(terms), per_term(terms))
  expect_identical(.kw_key(character()), character())
})

test_that("brackets are worked out only where there are brackets, with the same result", {
  x <- c("VOICE ASSISTANT(S)", "NATURAL LANGUAGE PROCESSING (NLP)", "PLAIN TERM", "LEARNING (MACHINE)")
  out <- .kw_brackets(x)
  expect_identical(out$term, c("VOICE ASSISTANT", "NATURAL LANGUAGE PROCESSING", "PLAIN TERM", "LEARNING MACHINE"))
  expect_identical(out$short, c(NA, "NLP", NA, NA))
})

test_that("MinHash finds the pairs an exact all-pairs Jaccard finds, and nothing below the threshold", {
  set.seed(3)
  words <- c("MEMORY", "ATTENTION", "ANXIETY", "DEPRESSION", "SOCIAL", "WORKING", "SELF", "ESTEEM", "COGNITIVE",
             "CONTROL", "EMOTION", "REGULATION", "PERSONALITY", "TRAIT", "STRESS", "COPING")
  base <- unique(replicate(250, paste(sample(words, sample(2:3, 1)), collapse = " ")))
  typo <- vapply(base[1:80], \(t) { i <- sample(2:(nchar(t) - 1L), 1); substr(t, i, i) <- "Q"; t }, "")
  terms <- unique(c(base, typo))
  grams <- .kw_trigrams(terms)
  sets <- split(grams$code, grams$term)
  all_pairs <- utils::combn(length(terms), 2L)
  jaccard <- apply(all_pairs, 2L, \(p) {
    a <- sets[[p[1L]]]
    b <- sets[[p[2L]]]
    length(intersect(a, b)) / length(union(a, b))
  })
  truth <- paste(all_pairs[1L, jaccard >= 0.7], all_pairs[2L, jaccard >= 0.7])
  found <- .kw_minhash_pairs(terms)
  found_key <- paste(found$a, found$b)
  expect_gt(length(truth), 50L)
  expect_gte(mean(truth %in% found_key), 0.95)
  expect_true(all(found_key %in% truth))
  expect_identical(.kw_minhash_pairs(terms), found)
  expect_identical(nrow(.kw_minhash_pairs("ONE")), 0L)
})

test_that("groups are stars around the most used form, never chains", {
  papers <- c(10, 5, 1, 20, 3)
  # 2-1 and 3-2 are spelled alike, 3-1 less so; 5 is an acronym of 4.
  spelling <- data.frame(a = c(1L, 2L, 1L), b = c(2L, 3L, 3L), jaccard = c(0.9, 0.8, 0.75))
  acronym <- data.frame(a = 5L, b = 4L)
  expect_identical(.kw_groups(spelling, acronym, papers), c(1L, 1L, 1L, 4L, 4L))
  # A keyword joins its most similar neighbour in more papers, not a chain end.
  chain <- data.frame(a = c(1L, 2L), b = c(2L, 3L), jaccard = c(0.72, 0.9))
  expect_identical(.kw_groups(chain, data.frame(a = integer(), b = integer()), c(100, 50, 10)), c(1L, 1L, 1L))
  # No spelling link points into an acronym, so an acronym and its long form never loop.
  loop <- data.frame(a = 1L, b = 2L, jaccard = 0.8)
  expect_identical(.kw_groups(loop, data.frame(a = 2L, b = 1L), c(5, 50)), c(1L, 1L))
  expect_identical(.kw_groups(spelling[0, ], acronym[0, ], c(1, 2)), 1:2)
})

# ---- level = "all" and keywords_merge() ------------------------------------

decision_papers <- function() {
  data.frame(
    TI = sprintf("Title %d", 1:8),
    DE = c("CHATBOT; NATURAL LANGUAGE PROCESSING (NLP)", "CHAT-BOTS; NLP", "CHATBOT; NLP",
           "CONVERSATIONAL AGENT; INTERPERSONAL JUSTICE", "INTERPERSONAL INJUSTICE; NLP",
           "INTERPERSONAL JUSTICE", "SELF-ESTEEM", "SELF ESTEEM SCALE"),
    ID = c("CHATBOTS", NA, NA, NA, NA, NA, "SELF ESTEEM", NA)
  )
}

write_checked <- function(sheet, answers) {
  checked <- .kr_read_csv(sheet)
  checked$merge <- answers[checked$keyword]
  unlink(sheet)
  .kr_write_csv(checked, sheet)
  invisible(checked)
}

test_that("level = 'all' merges nothing and writes every merge with its status", {
  sheet <- tempfile(fileext = ".csv")
  papers <- decision_papers()
  out <- kc(papers, columns = c("DE", "ID"), level = "all", decisions = sheet, min_papers = 1)
  expect_identical(out, papers)
  written <- .kr_read_csv(sheet)
  expect_named(written, c("group", "name", "keyword", "keyword_backup", "status", "papers", "source", "example"))
  expect_identical(written$keyword_backup, written$keyword)
  expect_false("merge" %in% names(written))
  expect_setequal(written$status, c("single", "confirmed", "needs_revision"))
  expect_identical(subset(written, keyword == "CHAT-BOTS")$status, "confirmed")
  expect_identical(subset(written, keyword == "CHAT-BOTS")$name, "CHATBOT")
  expect_identical(subset(written, keyword == "NLP")$status, "needs_revision")
  expect_identical(subset(written, keyword == "NLP")$name, "NATURAL LANGUAGE PROCESSING")
  expect_identical(subset(written, keyword == "NLP")$source, "acronym")
  expect_identical(subset(written, keyword == "INTERPERSONAL INJUSTICE")$name, "INTERPERSONAL JUSTICE")
  # No name rows; the group whose name has most papers comes first.
  expect_false(any(written$keyword == written$name & written$status != "single"))
  expect_identical(written$name[1], "CHATBOT")
  expect_true(all(subset(written, status != "confirmed")$example %in% papers$TI))
  prompt <- readLines(sub("\\.csv$", "_prompt.txt", sheet))
  expect_true(any(grepl("needs_revision", prompt)))
  expect_error(kc(papers, level = "all", decisions = sheet), class = "saqrmisc_bad_input")
})

test_that("min_papers keeps rare keywords out of the sheet", {
  sheet <- tempfile(fileext = ".csv")
  kc(decision_papers(), level = "all", decisions = sheet, min_papers = 2)
  written <- .kr_read_csv(sheet)
  expect_true(all(subset(written, status != "confirmed")$papers >= 2))
  expect_false("INTERPERSONAL INJUSTICE" %in% written$keyword)
})

test_that("keywords_merge applies yes, keeps no, and undoes a confirmed merge marked no", {
  sheet <- tempfile(fileext = ".csv")
  papers <- decision_papers()
  kc(papers, columns = c("DE", "ID"), level = "all", decisions = sheet, min_papers = 1)
  write_checked(sheet, c(NLP = "yes", "INTERPERSONAL INJUSTICE" = "no", "SELF-ESTEEM" = "No "))
  out <- suppressMessages(keywords_merge(papers, decisions = sheet, columns = c("DE", "ID")))
  expect_identical(out$DE[2], "CHATBOT; NATURAL LANGUAGE PROCESSING")
  expect_identical(out$DE[5], "INTERPERSONAL INJUSTICE; NATURAL LANGUAGE PROCESSING")
  expect_identical(out$DE[7], "SELF-ESTEEM")
  expect_identical(out$ID[1], "CHATBOT")
  # The data before or after cleaning gives the same result.
  cleaned <- kc(papers, columns = c("DE", "ID"))
  expect_identical(suppressMessages(keywords_merge(cleaned, decisions = sheet, columns = c("DE", "ID")))$DE[-7],
                   out$DE[-7])
  expect_message(keywords_merge(papers, decisions = sheet), "1 keyword\\(s\\) marked yes merged into their name")
})

test_that("keywords_merge takes the sheet as a data frame and does not need status", {
  sheet <- tempfile(fileext = ".csv")
  papers <- decision_papers()
  kc(papers, columns = c("DE", "ID"), level = "all", decisions = sheet, min_papers = 1)
  checked <- write_checked(sheet, c(NLP = "yes", "INTERPERSONAL INJUSTICE" = "no", "SELF-ESTEEM" = "no"))
  from_file <- suppressMessages(keywords_merge(papers, decisions = sheet, columns = c("DE", "ID")))
  # As an LLM tool returns it: status overwritten, the prompt pasted below.
  llm <- checked
  llm$status <- "success"
  prompt_rows <- llm[seq_len(2L), ]
  prompt_rows[] <- NA
  prompt_rows$merge <- "no"
  llm <- rbind(llm, prompt_rows)
  from_frame <- suppressMessages(keywords_merge(papers, decisions = llm, columns = c("DE", "ID")))
  expect_identical(from_frame, from_file)
  expect_identical(from_frame$DE[7], "SELF-ESTEEM")
  expect_identical(from_frame$DE[2], "CHATBOT; NATURAL LANGUAGE PROCESSING")
  expect_message(keywords_merge(papers, decisions = llm), "from the decisions data frame")
  # No status column at all works the same.
  expect_identical(suppressMessages(keywords_merge(papers, decisions = subset(llm, select = -status),
                                                   columns = c("DE", "ID"))), from_file)
  expect_error(keywords_merge(papers, decisions = list(a = 1)), class = "saqrmisc_bad_input")
})

test_that("merge_column names the column of answers", {
  sheet <- tempfile(fileext = ".csv")
  papers <- decision_papers()
  kc(papers, columns = c("DE", "ID"), level = "all", decisions = sheet, min_papers = 1)
  checked <- write_checked(sheet, c(NLP = "yes", "INTERPERSONAL INJUSTICE" = "no", "SELF-ESTEEM" = "no"))
  expected <- suppressMessages(keywords_merge(papers, decisions = checked, columns = c("DE", "ID")))
  # Two reviewers in one sheet, no column called merge.
  two <- transform(checked, merge_KB = merge, merge_LLM = ifelse(is.na(merge), NA, "no"), merge = NULL)
  by_kb <- suppressMessages(keywords_merge(papers, decisions = two, columns = c("DE", "ID"), merge_column = "merge_KB"))
  expect_identical(by_kb, expected)
  by_llm <- suppressMessages(keywords_merge(papers, decisions = two, columns = c("DE", "ID"), merge_column = "merge_LLM"))
  expect_identical(by_llm$DE[2], "CHATBOT; NLP")
  # Invariant: the default is the column merge, and other answer columns are not read.
  both <- transform(checked, merge_other = "yes")
  expect_identical(suppressMessages(keywords_merge(papers, decisions = both, columns = c("DE", "ID"))), expected)
  expect_error(keywords_merge(papers, decisions = two), class = "saqrmisc_bad_input")
  expect_error(keywords_merge(papers, decisions = two, merge_column = "merge_XX"), class = "saqrmisc_bad_input")
  expect_error(keywords_merge(papers, decisions = two, merge_column = c("merge_KB", "merge_XX")),
               class = "saqrmisc_bad_input")
  expect_error(keywords_merge(papers, decisions = two, merge_column = c("merge_KB", "merge_KB")),
               class = "saqrmisc_bad_input")
  expect_error(keywords_merge(papers, decisions = two, merge_column = character()), class = "saqrmisc_bad_input")
  expect_error(keywords_merge(papers, decisions = two, merge_column = NA_character_), class = "saqrmisc_bad_input")
  expect_error(keywords_merge(papers, decisions = transform(two, merge_KB = "maybe"), merge_column = "merge_KB"),
               class = "saqrmisc_bad_input")
})

test_that("of several merge columns the first with an answer decides each row", {
  sheet <- tempfile(fileext = ".csv")
  papers <- decision_papers()
  kc(papers, columns = c("DE", "ID"), level = "all", decisions = sheet, min_papers = 1)
  checked <- write_checked(sheet, c(NLP = "yes", "INTERPERSONAL INJUSTICE" = "no"))
  merged <- \(decisions, ...) suppressMessages(keywords_merge(papers, decisions = decisions, columns = c("DE", "ID"), ...))
  # The human answered NLP and INTERPERSONAL INJUSTICE; the model disagrees on
  # both and alone answers SELF-ESTEEM (a confirmed merge it undoes).
  model <- c(NLP = "no", "INTERPERSONAL INJUSTICE" = "yes", "SELF-ESTEEM" = "no")
  two <- transform(checked, merge_KB = merge, merge_LLM = unname(model[keyword]), merge = NULL)
  human_first <- merged(two, merge_column = c("merge_KB", "merge_LLM"))
  expect_identical(human_first$DE[2], "CHATBOT; NATURAL LANGUAGE PROCESSING")
  expect_identical(human_first$DE[5], "INTERPERSONAL INJUSTICE; NATURAL LANGUAGE PROCESSING")
  expect_identical(human_first$DE[7], "SELF-ESTEEM")
  # The same as one column holding the human's answers, then the model's.
  coalesced <- transform(two, merge = ifelse(is.na(merge_KB), merge_LLM, merge_KB))
  expect_identical(human_first, merged(coalesced))
  # The other order gives the model's answers where it has them.
  model_first <- merged(two, merge_column = c("merge_LLM", "merge_KB"))
  expect_identical(model_first$DE[2], "CHATBOT; NLP")
  expect_identical(model_first$DE[5], "INTERPERSONAL JUSTICE; NLP")
  # A second column with no answers changes nothing.
  expect_identical(merged(transform(two, merge_LLM = NA), merge_column = c("merge_KB", "merge_LLM")),
                   merged(two, merge_column = "merge_KB"))
  expect_error(merged(transform(two, merge_LLM = "maybe"), merge_column = c("merge_KB", "merge_LLM")),
               class = "saqrmisc_bad_input")
})

test_that("rows match on keyword_backup", {
  sheet <- tempfile(fileext = ".csv")
  papers <- decision_papers()
  kc(papers, level = "all", decisions = sheet, min_papers = 1)
  checked <- .kr_read_csv(sheet)
  checked$keyword[checked$keyword_backup == "NLP"] <- "edited by hand"
  checked$merge[checked$keyword_backup == "NLP"] <- "yes"
  unlink(sheet)
  .kr_write_csv(checked, sheet)
  out <- suppressMessages(keywords_merge(papers, decisions = sheet))
  expect_identical(out$DE[1:3], rep("CHATBOT; NATURAL LANGUAGE PROCESSING", 3L))
})

test_that("a sheet is validated", {
  bad <- tempfile(fileext = ".csv")
  .kr_write_csv(data.frame(keyword = "A", name = "B", status = "needs_revision", merge = "maybe"), bad)
  expect_error(keywords_merge(decision_papers(), decisions = bad), class = "saqrmisc_bad_input")
  no_cols <- tempfile(fileext = ".csv")
  .kr_write_csv(data.frame(keyword = "A", merge = "yes"), no_cols)
  expect_error(keywords_merge(decision_papers(), decisions = no_cols), class = "saqrmisc_bad_input")
  expect_error(keywords_merge(decision_papers()), class = "saqrmisc_bad_input")
  expect_error(keywords_merge(decision_papers(), decisions = tempfile(fileext = ".csv")), class = "saqrmisc_bad_input")
})

test_that("the sheet round-trips through .xlsx, with the prompt in a second tab", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  sheet <- tempfile(fileext = ".xlsx")
  kc(decision_papers(), level = "all", decisions = sheet, min_papers = 1)
  expect_identical(readxl::excel_sheets(sheet), c("decisions", "prompt"))
  checked <- as.data.frame(readxl::read_excel(sheet))
  checked$merge[checked$keyword == "NLP"] <- "yes"
  unlink(sheet)
  writexl::write_xlsx(list(decisions = checked), sheet)
  out <- suppressMessages(keywords_merge(decision_papers(), decisions = sheet))
  expect_identical(out$DE[2], "CHATBOT; NATURAL LANGUAGE PROCESSING")
})

test_that("every keyword in min_papers or more papers is in the sheet, grouped or single", {
  sheet <- tempfile(fileext = ".csv")
  kc(decision_papers(), level = "all", decisions = sheet, min_papers = 1)
  written <- .kr_read_csv(sheet)
  expect_true(all(c("CONVERSATIONAL AGENT", "SELF ESTEEM SCALE") %in% subset(written, status == "single")$keyword))
  expect_false(anyDuplicated(subset(written, status != "confirmed")$keyword) > 0L)
})

test_that("by = 'edit' maps each untouched keyword_backup to its edited keyword", {
  sheet <- tempfile(fileext = ".csv")
  papers <- decision_papers()
  kc(papers, columns = c("DE", "ID"), level = "all", decisions = sheet, min_papers = 1)
  edited <- .kr_read_csv(sheet)
  # OpenRefine-style: a candidate edited into its name, a single keyword renamed, a case-only edit.
  edited$keyword[edited$keyword_backup == "NLP"] <- "Natural Language Processing"
  edited$keyword[edited$keyword_backup == "CONVERSATIONAL AGENT"] <- "CHATBOT"
  edited$keyword[edited$keyword_backup == "INTERPERSONAL INJUSTICE"] <- "interpersonal injustice"
  edited$merge <- "no"
  unlink(sheet)
  .kr_write_csv(edited, sheet)
  expect_message(out <- keywords_merge(papers, decisions = sheet, by = "edit", columns = c("DE", "ID")),
                 "2 edited keyword\\(s\\) applied, 0 to a spelling not in the data")
  # NLP becomes the long form; CONVERSATIONAL AGENT becomes CHATBOT; case alone changes nothing.
  expect_identical(out$DE[1:3], rep("CHATBOT; NATURAL LANGUAGE PROCESSING", 3L))
  expect_identical(out$DE[4], "CHATBOT; INTERPERSONAL JUSTICE")
  expect_identical(out$DE[5], "INTERPERSONAL INJUSTICE; NATURAL LANGUAGE PROCESSING")
})

test_that("by = 'edit' on a confirmed row moves only that spelling", {
  sheet <- tempfile(fileext = ".csv")
  papers <- decision_papers()
  kc(papers, columns = c("DE", "ID"), level = "all", decisions = sheet, min_papers = 1)
  edited <- .kr_read_csv(sheet)
  edited$keyword[edited$keyword_backup == "CHAT-BOTS"] <- "CHAT BOTS (OTHER)"
  unlink(sheet)
  .kr_write_csv(edited, sheet)
  out <- suppressMessages(keywords_merge(papers, decisions = sheet, by = "edit", columns = c("DE", "ID")))
  expect_identical(out$DE[2], "CHAT BOTS OTHER; NLP")
  expect_identical(out$DE[1], "CHATBOT; NATURAL LANGUAGE PROCESSING")
  expect_identical(out$ID[1], "CHATBOT")
})

test_that("by = 'edit' needs keyword and keyword_backup", {
  sheet <- tempfile(fileext = ".csv")
  .kr_write_csv(data.frame(keyword = "A", name = "A", status = "name", merge = NA), sheet)
  expect_error(keywords_merge(decision_papers(), decisions = sheet, by = "edit"), class = "saqrmisc_bad_input")
})

test_that("invisible characters and odd spaces are cleaned, so look-alike spellings are one keyword", {
  papers <- data.frame(DE = c("DEPRESSION", "DEPRESSION\u200c", "\u00a0DEPRESSION", "MENTAL\u00a0HEALTH",
                              "MENTAL HEALTH", "DEPRE\u00adSSION"))
  expect_identical(kc(papers)$DE, c(rep("DEPRESSION", 3L), rep("MENTAL HEALTH", 2L), "DEPRESSION"))
  sheet <- tempfile(fileext = ".csv")
  kc(papers, level = "all", decisions = sheet, min_papers = 1)
  expect_false(any(.kr_read_csv(sheet)$status == "confirmed"))
})

test_that("candidates come from word order, initials and stem, each named in source", {
  skip_if_not_installed("SnowballC")
  papers <- data.frame(TI = sprintf("T%d", 1:8), DE = c(
    "CLINICAL PSYCHOLOGY; NATURAL LANGUAGE PROCESSING; BEHAVIOR", "PSYCHOLOGY, CLINICAL; NLP; BEHAVIOUR",
    "WORK-FAMILY CONFLICT; PSYCHOLOGICAL", "FAMILY-WORK CONFLICT; PSYCHOLOGY",
    "WORK-FAMILY CONFLICT; ARTIFICIAL INTELLIGENCE", "AI; CLINICAL PSYCHOLOGY", "ARTIFICIAL INTELLIGENCE; BEHAVIOR",
    "PSYCHOLOGY"))
  sheet <- tempfile(fileext = ".csv")
  out <- kc(papers, level = "all", decisions = sheet, min_papers = 1)
  expect_identical(out, papers)
  asked <- subset(.kr_read_csv(sheet), status == "needs_revision", select = c(keyword, name, source))
  expected <- data.frame(
    keyword = c("AI", "PSYCHOLOGY, CLINICAL", "PSYCHOLOGICAL", "FAMILY-WORK CONFLICT", "NLP"),
    name = c("ARTIFICIAL INTELLIGENCE", "CLINICAL PSYCHOLOGY", "PSYCHOLOGY", "WORK-FAMILY CONFLICT",
             "NATURAL LANGUAGE PROCESSING"),
    source = c("initials", "word order", "stem", "word order", "initials"))
  sorted <- \(t) { t <- t[order(t$keyword), ]; rownames(t) <- NULL; t }
  expect_identical(sorted(asked), sorted(expected))
})

test_that("key pairs link each keyword to the one in most papers sharing its key", {
  expect_identical(.kw_key_pairs(c("x", "y", "x", NA, "x"), c(1, 5, 9, 3, 2), "k"),
                   data.frame(a = c(1L, 5L), b = c(3L, 3L), source = c("k", "k")))
  expect_identical(.kw_key_word_set(c("PSYCHOLOGY, CLINICAL", "CLINICAL PSYCHOLOGY")),
                   rep("CLINICAL PSYCHOLOGY", 2L))
  expect_true(is.na(.kw_key_bigrams("CDC")))
  expect_identical(.kw_initials_pairs(c("NLP", "NATURAL LANGUAGE PROCESSING", "NEW LIFE PLAN"), c(5, 9, 2)),
                   data.frame(a = c(1L, 1L), b = c(2L, 3L), source = c("initials", "initials")))
  expect_identical(.kw_jaccard(.kw_trigrams(c("ABCD", "ABCE")), 1L, 2L), 1 / 3)
})
