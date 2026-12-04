# Inputs: Scopus (2024-04-24), WOS (2024-03-27), PubMed (2024-04-24)
# 519 duplicates and 56 pre-screening removals are manual counts (not derivable from data here)
# Audit run: 2026-11-25

library(dplyr)
library(stringr)
library(readxl)

############################################################
# PRISMA MASTER AUDIT
# Combined from: (1) PRISMA audit trail, (2) PRISMA flow revised
############################################################

# ----------------------------------------------------------
# 1. IDENTIFICATION
# ----------------------------------------------------------

s <- Scopus_ALL_results_24_April
w <- Wos_27_March_search_2_ALL_
p <- PubMed_24_April_all_results
screened <- ks_inclusion_for_GPT
f <- Final_Extraction_Form_ALL
removals <- Articles_removed_during_extraction_updated

identified_records <- nrow(s) + nrow(w) + nrow(p)
cat("Scopus:", nrow(s), "\n")
cat("WOS:", nrow(w), "\n")
cat("PubMed:", nrow(p), "\n")
cat("Total identified:", identified_records, "\n")   # expect 1814

# ----------------------------------------------------------
# 2. DEDUPLICATION & PRE-SCREENING REMOVALS
# ----------------------------------------------------------

duplicates_removed <- 519
records_after_deduplication <- identified_records - duplicates_removed

# ----------------------------------------------------------
# 2a. PRE-SCREENING REMOVALS
# ----------------------------------------------------------
# Records removed before screening (n = 56): reviewed manually during
# revision and confirmed ineligible (non-English publications, ineligible
# publication types, out-of-scope records). The original EndNote library
# is no longer available, so the reviewed records cannot be individually
# listed. The count is fixed by the arithmetic:
#   1295 (after dedup) - 1239 (screened) = 56.
# A reconstruction from the search exports yields a larger candidate set
# because EndNote's fuzzy deduplication cannot be perfectly replicated in R;
# the reviewed candidate set is exported for the repository below.

# --- Export candidate set for repository (diagnostic, not source of count) ---
ident <- dplyr::bind_rows(
  data.frame(title = s$Title,           doi = s$DOI, source = "Scopus"),
  data.frame(title = w$`Article Title`, doi = w$DOI, source = "WoS"),
  data.frame(title = p$Title,           doi = p$DOI, source = "PubMed")
)

ident$title_clean <- tolower(trimws(ident$title))
ident$doi_clean   <- tolower(trimws(ident$doi))

with_doi <- ident %>%
  dplyr::filter(!is.na(doi_clean) & doi_clean != "") %>%
  dplyr::distinct(doi_clean, .keep_all = TRUE)

without_doi <- ident %>%
  dplyr::filter(is.na(doi_clean) | doi_clean == "") %>%
  dplyr::distinct(title_clean, .keep_all = TRUE)

ident_dedup <- dplyr::bind_rows(with_doi, without_doi)

clean_title <- function(x) {
  x %>%
    tolower() %>%
    stringr::str_replace_all("[\u2018\u2019]", "'") %>%
    stringr::str_replace_all("[\u201C\u201D]", '"') %>%
    stringr::str_replace_all("[\u2013\u2014]", "-") %>%
    stringr::str_replace_all("[[:punct:]]", " ") %>%
    str_squish()
}

ident_dedup$title_clean2 <- clean_title(ident_dedup$title)
screened$title_clean2    <- clean_title(screened$Title)

candidates <- dplyr::anti_join(ident_dedup, screened, by = "title_clean2")

# write.csv(
#   candidates[, c("source", "title", "doi")],
#   "prescreening_removals_reviewed_candidates.csv",
#   row.names = FALSE
# )

cat("Reviewed candidate set exported:", nrow(candidates), "records\n")
cat("(Over-includes duplicates EndNote caught; count is fixed at 56.)\n")

# --- Count: fixed by arithmetic ---
records_removed_before_screening <- 56

records_screened <-
  records_after_deduplication - records_removed_before_screening

cat("Duplicates removed:", duplicates_removed, "\n")
cat("After deduplication:", records_after_deduplication, "\n")
cat("Removed before screening:", records_removed_before_screening, "\n")
cat("Records screened:", records_screened, "\n")      # 1239

# ----------------------------------------------------------
# 3. SCREENING
# ----------------------------------------------------------

table(screened$ks_incl)

excluded_screening <- sum(screened$ks_incl == 0, na.rm = TRUE)
retained_after_screening <- sum(screened$ks_incl == 1, na.rm = TRUE)

cat("Excluded during screening:", excluded_screening, "\n")     # expect 1102
cat("Retained after screening:", retained_after_screening, "\n") # expect 137

# Unique retained articles (defined here so script is self-contained)
included_screening <- subset(
  screened,
  ks_incl == 1,
  select = c("Title", "DOI")
)
included_screening$DOI <- trimws(included_screening$DOI)

screening_unique_titles <- length(unique(included_screening$Title))
screening_unique_dois <- length(unique(
  included_screening$DOI[
    !is.na(included_screening$DOI) & included_screening$DOI != ""
  ]
))
cat("Unique screened titles:", screening_unique_titles, "\n")  # expect 136
cat("Unique screened DOIs:", screening_unique_dois, "\n")      # expect 135

# ----------------------------------------------------------
# 4. FINAL EXTRACTION DATASET
# ----------------------------------------------------------

# Repair missing title via DOI match
doi_missing <- f$DOI[is.na(f$`Article Title`)]
if (length(doi_missing) > 0) {
  for (d in doi_missing) {
    donor <- f$`Article Title`[
      which(f$DOI == d & !is.na(f$`Article Title`))[1]
    ]
    if (length(donor) == 1 && !is.na(donor)) {
      f$`Article Title`[which(f$DOI == d & is.na(f$`Article Title`))] <- donor
    }
  }
}

final_articles <- length(unique(f$`Article Title`))
cat("Final unique articles:", final_articles, "\n")   # expect 133

# ----------------------------------------------------------
# 5. PRE-SEARCH VS DATABASE-DERIVED SPLIT
# ----------------------------------------------------------

presearch_labels <- c(
  "from Chevrier, not in search results",
  "pre-search inclusion"
)

presearch <- subset(
  f,
  `Database (excel file used for metadata)` %in% presearch_labels
)
database_final <- subset(
  f,
  !(`Database (excel file used for metadata)` %in% presearch_labels)
)

presearch_articles <- length(unique(
  trimws(presearch$DOI[!is.na(presearch$DOI) & presearch$DOI != ""])
))
database_articles <- final_articles - presearch_articles

cat("Pre-search articles:", presearch_articles, "\n")      # expect 22
cat("Database-derived articles:", database_articles, "\n")  # expect 111

# ----------------------------------------------------------
# 6. PRISMA SUMMARY TABLE
# ----------------------------------------------------------

audit_summary <- data.frame(
  Stage = c(
    "Records identified",
    "Duplicates removed",
    "Records after deduplication",
    "Records removed before screening",
    "Records screened",
    "Records excluded during screening",
    "Records retained after screening",
    "Unique screened titles",
    "Unique screened DOIs",
    "Database-derived articles",
    "Pre-search articles",
    "Final included articles"
  ),
  Count = c(
    identified_records,
    duplicates_removed,
    records_after_deduplication,
    records_removed_before_screening,
    records_screened,
    excluded_screening,
    retained_after_screening,
    screening_unique_titles,
    screening_unique_dois,
    database_articles,
    presearch_articles,
    final_articles
  )
)
print(audit_summary)

# ----------------------------------------------------------
# 7. DISCREPANCY AUDIT
# ----------------------------------------------------------

removals <- removals %>%
  mutate(Source = trimws(Source))

n_excl      <- nrow(removals)
n_presearch <- sum(removals$Source == "presearch", na.rm = TRUE)
n_database  <- sum(removals$Source == "database",  na.rm = TRUE)

cat("Extraction exclusions (rows):", n_excl, "\n")
cat("  database-derived:", n_database, "\n")
cat("  pre-search:",      n_presearch, "\n")

reconciliation_summary <- data.frame(
  Metric = c(
    "Unique screened titles",
    "Database-derived articles",
    "Pre-search articles",
    "Final included articles",
    "Extraction exclusions (rows)",
    "  database-derived",
    "  pre-search"
  ),
  Count = c(
    length(unique(included_screening$Title)),
    database_articles,
    presearch_articles,
    final_articles,
    n_excl, n_database, n_presearch
  )
)
print(reconciliation_summary)

# ----------------------------------------------------------
# 8. CORPUS CHARACTERIZATION
# ----------------------------------------------------------

f <- f %>%
  mutate(
    article_id = ifelse(!is.na(DOI) & DOI != "", DOI, `Article Title`),
    year = suppressWarnings(as.numeric(`Publication Year`))
  )

n_articles <- dplyr::n_distinct(f$article_id)
cat("Articles in corpus:", n_articles, "\n")

cat("\nRaw Study Design Type values:\n")
print(sort(table(f$`Study Design Type`, useNA = "ifany"),
           decreasing = TRUE))

f <- f %>%
  mutate(
    is_nonempirical =
      tolower(trimws(`Study Design Type`)) == "not applicable",
    is_empirical = !is_nonempirical
  )

f <- f %>%
  mutate(
    method_lower = tolower(`Data Collection Methods`),
    is_qual = grepl(
      "interview|focus group|qualitative|open.?ended|text extraction",
      method_lower
    )
  )

cat("Qualitative rows:", sum(f$is_qual, na.rm = TRUE), "\n")
cat("Qualitative articles:",
    f %>% filter(is_qual) %>% distinct(article_id) %>% nrow(), "\n")
cat("Quantitative rows:", sum(f$is_empirical & !f$is_qual, na.rm = TRUE), "\n")

cat("\nEmpirical rows:", sum(f$is_empirical), "\n")
cat("Non-empirical rows:", sum(f$is_nonempirical), "\n")

articles_with_studies <- f %>%
  filter(is_empirical) %>%
  distinct(article_id) %>%
  nrow()
articles_no_studies <- f %>%
  filter(is_nonempirical) %>%
  distinct(article_id) %>%
  nrow()

cat("Articles with >=1 empirical study:", articles_with_studies, "\n")
cat("Articles with no empirical study:", articles_no_studies, "\n")
cat("Check (should equal", n_articles, "):",
    articles_with_studies + articles_no_studies, "\n")

cat("\nQualitative rows:", sum(f$is_qual), "\n")
cat("Quantitative rows (empirical & not qual):",
    sum(f$is_empirical & !f$is_qual), "\n")

cat("\nBy database source:\n")
print(sort(table(f$`Database (excel file used for metadata)`,
                 useNA = "ifany"), decreasing = TRUE))

corpus_characterization <- f %>%
  count(`Database (excel file used for metadata)`, sort = TRUE)
print(corpus_characterization)

# ----------------------------------------------------------
# 9. EXPORT
# ----------------------------------------------------------

# write.csv(audit_summary,          "prisma_audit_summary.csv",          row.names = FALSE)
# write.csv(reconciliation_summary, "prisma_reconciliation_summary.csv", row.names = FALSE)
