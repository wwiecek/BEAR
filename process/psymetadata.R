# Prepare package datasets, retaining their documented effect-size scales.
library(psymetadata)
library(tidyverse)
source("R/settings.R")
source("R/write_summary.R")

ps_items <- data(package = "psymetadata")$results %>%
  as_tibble() %>%
  pull(Item) %>%
  as.character()

# Classify the selected yi/vi fields using psymetadata 1.0.1 help pages.
fisher_subsets <- c("agadullina2018", "barroso2021", "steffens2020",
                    "nuijten2020")
raw_subsets <- c("gamble2019", "maccann2020", "stasielowicz2019a",
                 "stasielowicz2019b", "stasielowicz2020", "manylabs2018")
smd_subsets <- c("aksayli2019", "coles2019", "gnambs2020", "lowe2020",
                 "maldonado2020", "manybabies2020", "noble2019", "sala2019",
                 "schroeder2020", "spaniol2020", "stramaccia2021", "wibbelink2017")
stopifnot(setequal(ps_items, c(fisher_subsets, raw_subsets, smd_subsets)))

load_psy <- function(item) {
  e <- new.env(parent = emptyenv())
  data(list = item, package = "psymetadata", envir = e)
  e[[item]]
}

standardise_psy <- function(df, group) {
  df <- as_tibble(df)
  
  pick1 <- function(cands) {
    hit <- cands[cands %in% names(df)][1]
    if (length(hit) == 0) NA_character_ else hit
  }
  
  get_num <- function(col) {
    if (is.na(col) || !(col %in% names(df))) return(rep(NA_real_, nrow(df)))
    suppressWarnings(as.numeric(as.character(df[[col]])))
  }
  
  # ---- year (robust): column if present, else regex from a text field ----
  year_col <- pick1(c("pub_year", "year", "study_year", "studyyear", "publication_year"))
  year <- suppressWarnings(readr::parse_integer(as.character(if (!is.na(year_col)) df[[year_col]] else NA)))
  
  if (all(is.na(year))) {
    txt_col <- pick1(c("author", "authors", "title", "brief_title", "study_title"))
    if (!is.na(txt_col)) {
      year <- suppressWarnings(as.integer(stringr::str_extract(as.character(df[[txt_col]]),
                                                               "(19\\d{2}|20\\d{2})")))
    } else {
      year <- rep(NA_integer_, nrow(df))
    }
  }
  year <- ifelse(year < 1900 | year > 2026, NA_integer_, year)
  
  # ---- sample size (ss): try common columns, else sums ----
  ss <- dplyr::coalesce(
    get_num("ss"),
    get_num("n"),
    get_num("ni"),
    get_num("n_total"),
    get_num("participants"),
    get_num("n1") + get_num("n2"),
    get_num("n_treatment") + get_num("n_control")
  )
  
  # metaid
  if(group == "manylabs2018")
    metaid <- df$analysis
  else
    metaid <- NA_character_
  
  # ---- study id: use an existing numeric-ish id if present; else fill later ----
  sid_col <- pick1(c("study_id", "studyid", "id", "sample_id", "samp_id"))
  studyid_raw <- suppressWarnings(readr::parse_integer(as.character(if (!is.na(sid_col)) df[[sid_col]] else NA)))
  
  out <- tibble(
    group   = group,
    studyid = studyid_raw,
    b       = coalesce(get_num("yi"), get_num("yi_r")),
    se      = sqrt(coalesce(get_num("vi"), get_num("vi_r"))),
    year    = as.numeric(year),
    ss      = ss
  ) %>%
    filter(!is.na(b), !is.na(se), is.finite(b), is.finite(se), se > 0) %>%
    mutate(
      studyid = if_else(is.na(studyid), row_number(), studyid),
      z       = b / se,
      metaid  = as.character(metaid),
      subset   = as.character(group),
      year    = as.numeric(year),
      ss      = as.numeric(ss)
    ) %>%
    select(subset, metaid, studyid, year, z, b, se, ss)
  
  out
}


df_psymetadata <-
  ps_items %>%
  set_names() %>%
  map(load_psy) %>%
  imap_dfr(standardise_psy) %>%
  mutate(measure = if_else(subset %in% smd_subsets, "smd", "correlation"),
         effect_scale = case_when(subset %in% fisher_subsets ~ "fisher_z",
                                  subset %in% raw_subsets ~ "raw",
                                  TRUE ~ "smd")) %>%
  relocate(measure, effect_scale, .before = z)

# Validate source values and scale labels before saving -----

stopifnot(nrow(df_psymetadata) == 12367,
          all(df_psymetadata$measure %in% bear_measure_levels),
          all(df_psymetadata$effect_scale %in% bear_effect_scale_levels))
for (item in unique(df_psymetadata$subset)) {
  raw <- load_psy(item)
  yi <- if ("yi" %in% names(raw)) raw$yi else raw$yi_r
  vi <- if ("vi" %in% names(raw)) raw$vi else raw$vi_r
  keep <- !is.na(yi) & !is.na(vi) & is.finite(yi) & is.finite(vi) & vi > 0
  x <- filter(df_psymetadata, subset == item)
  stopifnot(isTRUE(all.equal(x$b, yi[keep], tolerance = 1e-12)),
            isTRUE(all.equal(x$se^2, vi[keep], tolerance = 1e-12)),
            isTRUE(all.equal(x$z, yi[keep]/sqrt(vi[keep]), tolerance = 1e-12)))
}

# Examples cover raw r, Fisher correlations, Cohen's d and Hedges' g.
for (item in c("gamble2019", "maccann2020", "stasielowicz2019a",
               "stasielowicz2019b", "stasielowicz2020", "manylabs2018"))
  stopifnot(all(filter(df_psymetadata, subset == item)$effect_scale == "raw"))
for (item in c("agadullina2018", "barroso2021", "steffens2020", "nuijten2020"))
  stopifnot(all(filter(df_psymetadata, subset == item)$effect_scale == "fisher_z"))
for (item in c("coles2019", "aksayli2019"))
  stopifnot(all(filter(df_psymetadata, subset == item)$measure == "smd"))

save_rds_summary(df_psymetadata, "data/psymetadata.rds")
rm(df_psymetadata)

