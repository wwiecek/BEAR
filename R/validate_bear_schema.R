# Validate the stable schema and categories of the combined BEAR dataset.

bear_schema_columns <- c(
  "dataset", "metaid", "studyid", "doi_meta", "doi_study",
  "method", "measure", "subset", "z",
  "b", "se", "year", "topic", "ss", "z_operator", "effect_scale", "p",
  "outcome_group", "source"
)

check_bear_schema <- function(bear) {
  if (!is.data.frame(bear))
    stop("BEAR must be a data frame.", call. = FALSE)

  if (!identical(names(bear), bear_schema_columns))
    stop("BEAR columns do not match the expected schema.", call. = FALSE)

  character_columns <- c(
    "dataset", "metaid", "studyid", "doi_meta", "doi_study",
    "method", "measure", "subset", "topic",
    "z_operator", "effect_scale", "outcome_group", "source"
  )
  numeric_columns <- c(
    "z", "b", "se", "year", "ss", "p"
  )

  if (!all(vapply(bear[character_columns], is.character, logical(1))))
    stop("BEAR character columns have unexpected types.", call. = FALSE)
  if (!all(vapply(bear[numeric_columns], is.numeric, logical(1))))
    stop("BEAR numeric columns have unexpected types.", call. = FALSE)
  if (any(vapply(bear, is.list, logical(1))))
    stop("BEAR must not contain list columns.", call. = FALSE)

  if (nrow(bear) == 0L || anyNA(bear$z))
    stop("BEAR must contain rows with non-missing z-values.", call. = FALSE)
  if (any(bear$p < 0 | bear$p > 1, na.rm = TRUE))
    stop("BEAR contains p-values outside [0, 1].", call. = FALSE)

  for (column in c("measure", "method", "effect_scale")) {
    allowed <- get(paste0("bear_", column, "_levels"))
    if (any(!is.na(bear[[column]]) & !bear[[column]] %in% allowed))
      stop("BEAR contains an unrecognised ", column, ".", call. = FALSE)
  }

  if (any(!is.na(bear$z_operator) & !bear$z_operator %in% c("<", "=", ">")))
    stop("BEAR contains an unrecognised z_operator.", call. = FALSE)
  if ("field" %in% names(bear))
    stop("BEAR must not contain the obsolete field column.", call. = FALSE)
  if (!"topic" %in% names(bear))
    stop("BEAR must contain topic.", call. = FALSE)
  if (!all(bear$dataset %in% names(bear_names)))
    stop("BEAR contains an unrecognised dataset.", call. = FALSE)

  invisible(TRUE)
}
