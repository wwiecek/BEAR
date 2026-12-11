# Process Kevin Lang's credibility revolution dataset for BEAR.
# The canonical output keeps one row per extracted hypothesis test.

library(tidyverse)
library(haven)
source("R/write_summary.R")
source("R/doi_lookup.R")

lang_path <- "data_raw/Lang/23259data/Data/cr_append.dta"
doi_keys <- c("paper_id", "source_title", "citation", "journal", "year",
              "lang_source")

# Helpers -----

decode_lang_text <- function(x) {
  vapply(x, function(s) {
    if (is.na(s)) return(NA_character_)
    code_points <- utf8ToInt(s)
    if (any(code_points > 255)) return(s)
    iconv(rawToChar(as.raw(code_points)), from = "MACINTOSH", to = "UTF-8")
  }, character(1), USE.NAMES = FALSE)
}

clean_character <- function(x) {
  na_if(str_squish(decode_lang_text(as.character(x))), "")
}

# Prepare data -----

lang_raw <- read_dta(lang_path, encoding = "latin1")

lang <- lang_raw %>%
  mutate(
    source_row = row_number(),
    estimate_id = str_c("Lang_", str_pad(source_row, 4, pad = "0")),
    paper_id = str_c("Lang_paper_", unique_paperid),
    studyid = paper_id,
    z = t,
    abs_z = abs(z),
    p = 2 * pnorm(-abs_z),
    significant = abs_z >= 1.96,
    lang_main_sample = abs_z >= 1.96 & abs_z < 10,
    lang_source_brodeur = Brodeur == 1,
    lang_source = if_else(lang_source_brodeur,
                          "Brodeur, Cook, and Heyes 2015/2018 source universe",
                          "Lang 2021 top-five additions")
  ) %>%
  transmute(
    dataset = "Lang",
    studyid,
    estimate_id,
    paper_id,
    citation = clean_character(citation),
    journal = clean_character(journal),
    year = as.integer(year),
    method = clean_character(method),
    method_merged = case_when(
      method %in% c("RCT (DID)", "RCT (IV)") ~ "RCT",
      method == "DID (matching)" ~ "DID",
      method %in% c("RD (DID)", "RD (IV)") ~ "RD",
      method %in% c("OLS", "matching", "SYSTEM-GMM", "IV-DID (matching)") ~
        NA_character_,
      TRUE ~ method
    ),
    z,
    abs_z,
    p,
    b = coef_dr,
    se = se_dr,
    significant,
    lang_main_sample,
    lang_source_brodeur,
    lang_source,
    source_file = lang_path,
    source_row,
    source_unique_paperid = unique_paperid,
    source_brodeur = Brodeur,
    source_mht = MHT,
    source_note = clean_character(note),
    source_author1 = clean_character(Author1),
    source_title = clean_character(title),
    source_table = table,
    source_report = clean_character(report),
    source_coef = coef,
    source_coef_derounded = coef_dr,
    source_coefid = coefid,
    source_se = se,
    source_se_derounded = se_dr,
    source_se2 = se2,
    source_se3 = se3,
    source_p_value = p_value,
    source_p_value_derounded = p_value_dr,
    source_p_value2 = p_value2,
    source_t_stat = t_stat,
    source_t_derounded = t,
    source_matlab_sample = matlab_sample
  )

# Bibliographic hotfixes -----
# Evidence and the distinction between source IDs and articles: Lang_doi_notes.md.
# Keep raw files, original labels and every test; consolidate article IDs only.
lang <- lang %>% mutate(
  source_title_original = source_title,
  studyid = case_when(
    source_unique_paperid %in% 2:5 ~ "Lang_paper_2",
    source_unique_paperid %in% 29:31 ~ "Lang_paper_29",
    source_unique_paperid %in% 42:43 ~ "Lang_paper_42",
    TRUE ~ paper_id),
  source_title = case_when(
    source_row %in% c(2052L, 2054L) ~
      source_title[match(2043L, source_row)],
    paper_id == "Lang_paper_223" ~
      "Financial development and the choice of trade partners",
    paper_id == "Lang_paper_324" ~ paste(
      "Women's schooling and fertility under low female labor force",
      "participation: Evidence from mobility restrictions in Israel"),
    TRUE ~ source_title))

# These adjudications override both old caches and subsequent automatic searches.
manual_dois <- if (file.exists("doi/Lang/final/doi_adjudications.csv")) {
  read_csv("doi/Lang/final/doi_adjudications.csv", show_col_types = FALSE) %>%
    deframe()
} else character()

# Attach DOIs -----

# Preserve current assignments, including independent manual corrections.
if (file.exists("data/Lang.rds")) {
  previous_lang <- readRDS("data/Lang.rds")
  if ("doi_study" %in% names(previous_lang)) {
    previous_lang <- rename(previous_lang, doi = doi_study)
  }
  if ("doi" %in% names(previous_lang)) {
    doi_key <- if ("estimate_id" %in% names(previous_lang)) "estimate_id" else "studyid"
    lang <- join_identifiers(lang, filter(previous_lang, !is.na(doi)), doi_key, "doi")
  }
}
if (file.exists("doi/Lang/derived/lang_doi_lookup.csv")) {
  lookup <- read_csv("doi/Lang/derived/lang_doi_lookup.csv",
                     show_col_types = FALSE)
  # Existing assignments may have been corrected since the mapping was written.
  if ("doi" %in% names(lang)) {
    lookup <- lookup %>% anti_join(filter(lang, !is.na(doi)), by = doi_keys)
  }
  lang <- join_identifiers(lang, lookup, doi_keys, "doi")
} else if (!"doi" %in% names(lang) &&
    file.exists("doi/Lang/derived/lang_doi_candidates.csv")) {
  lookup <- read_csv("doi/Lang/derived/lang_doi_candidates.csv",
                     show_col_types = FALSE)
  lang <- join_identifiers(lang, lookup, doi_keys, "doi")
}
# Approved journal-version assignments supersede the historical lookup.
if (file.exists("doi/Lang/derived/lang_doi_journal_lookup.csv")) {
  lookup <- read_csv("doi/Lang/derived/lang_doi_journal_lookup.csv",
                     show_col_types = FALSE) %>%
    filter(status == "matched") %>% select(paper_id, doi)
  stopifnot(!anyDuplicated(lookup$paper_id))
  lang <- lang %>% left_join(rename(lookup, doi_journal = doi), by = "paper_id")
  if (!"doi" %in% names(lang)) lang$doi <- NA_character_
  lang <- lang %>% mutate(doi = coalesce(doi_journal, doi)) %>% select(-doi_journal)
}
if (!"doi" %in% names(lang)) lang$doi <- NA_character_
lang <- lang %>% mutate(doi = coalesce(unname(manual_dois[studyid]), doi))
lang <- lang %>% rename(doi_study = doi)

# Use the historical cohort labels for cache joins and reader-facing labels here.
lang_public <- lang %>%
  mutate(lang_source = if_else(lang_source_brodeur,
                               "Brodeur Cook, and Heyes list of studies",
                               "Lang (2021 top-5 journals)")) %>%
  select(studyid, doi_study, source_title, citation, journal, year,
         method, method_merged, lang_source,
         z, p, b, se, source_mht, source_table, source_report,
         source_note, source_coef, source_se2, source_se3, source_p_value2,
         source_t_stat)
save_rds_summary(lang_public, "data/Lang.rds")
