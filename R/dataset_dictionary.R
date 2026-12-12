# Format summaries and write the dataset dictionaries used on the BEAR website.

format_n <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

format_pct <- function(x) {
  paste0(format(round(100 * x, 1), nsmall = 1, trim = TRUE), "%")
}

markdown_cell <- function(x) {
  x[is.na(x)] <- ""
  x <- gsub("\n", " ", x, fixed = TRUE)
  gsub("|", "\\\\|", x, fixed = TRUE)
}

compact_categories <- function(x, top_n = 5) {
  missing <- is.na(x) | as.character(x) == ""
  counts <- sort(table(x[!missing]), decreasing = TRUE)
  if (length(counts) > top_n) {
    other <- counts[-seq_len(top_n)]
    label <- paste0("Other (", length(other), " categories)")
    counts <- c(head(counts, top_n), setNames(sum(other), label))
  }
  if (any(missing)) counts <- c(counts, missing = sum(missing))
  total <- length(x)
  paste0(names(counts), " ", format_n(as.integer(counts)), " (",
         format_pct(as.integer(counts) / total), ")", collapse = "; ")
}

compact_numeric <- function(x) {
  missing_n <- sum(is.na(x))
  x <- x[!is.na(x)]
  if (length(x) == 0) return(paste0("all missing (n=", format_n(missing_n), ")"))
  qs <- quantile(x, probs = c(0.25, 0.5, 0.75), names = FALSE)
  summary <- paste0(
    "median ", format_n(round(qs[2])), " [",
    format_n(round(qs[1])), ", ", format_n(round(qs[3])), "]; range ",
    format_n(round(min(x))), "-", format_n(round(max(x)))
  )
  if (missing_n > 0) summary <- paste0(summary, "; missing ", format_n(missing_n))
  summary
}

logical_summary <- function(x) {
  total <- length(x)
  true_n <- sum(x %in% TRUE, na.rm = TRUE)
  missing_n <- sum(is.na(x))
  parts <- paste0("TRUE ", format_n(true_n), " (", format_pct(true_n / total), ")")
  if (missing_n > 0) {
    parts <- c(parts, paste0("missing ", format_n(missing_n), " (",
                             format_pct(missing_n / total), ")"))
  }
  paste(parts, collapse = "; ")
}

write_dataset_dictionary <- function(dictionary, public, introduction,
                                     dictionary_summary, out_file) {
  stopifnot(
    setequal(dictionary$variable, names(public)),
    all(table(dictionary$variable) == 1),
    dictionary$provenance %in% c("Original", "Derived", "Constructed")
  )

  dictionary$summary <- vapply(
    dictionary$variable, dictionary_summary, character(1), data = public
  )

  lines <- unlist(c(
    list(
      "## Data dictionary",
      "",
      introduction,
      ""
    ),
    lapply(unique(dictionary$group), function(group) {
      rows <- dictionary[dictionary$group == group, ]
      c(
        paste0("### ", group),
        "",
        "| Variable | Definition | Summary |",
        "|:--|:--|:--|",
        paste0("| `", markdown_cell(rows$variable), "` | ",
               markdown_cell(rows$definition), " | ",
               markdown_cell(rows$summary), " |"),
        ""
      )
    })
  ))

  writeLines(head(lines, -1), out_file)
  message("Wrote ", out_file)
}
