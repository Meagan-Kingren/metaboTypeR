# ============================================================
# body_composition.R
# metaboTypeR
#
# Lean and fat mass (DEXA, EchoMRI, ...) as per-animal
# covariates, from a separate file or from metadata columns.
# ============================================================


# Guess lean and fat mass columns from their names.

guess_body_composition_cols <- function(data) {

  numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]
  lean <- numeric_cols[grepl("lean|ffm|fat.?free", numeric_cols,
                             ignore.case = TRUE)]
  fat <- numeric_cols[grepl("(^|[^a-z])fat([^a-z]|$)|fat.?mass|^fat",
                            numeric_cols, ignore.case = TRUE) &
                        !grepl("free", numeric_cols, ignore.case = TRUE)]
  c(lean = if (length(lean)) lean[1] else "",
    fat = if (length(fat)) fat[1] else "")
}


#' Add Lean and Fat Mass to Time-Series Data
#'
#' Join per-animal body composition (for example DEXA or
#' EchoMRI lean and fat mass) to the data, as the standard
#' columns `LeanMass_g` and `FatMass_g`. These are then offered
#' as ANCOVA covariates by [mt_compare_outcome()] and
#' [mt_compare_trajectory()]; energy expenditure outcomes are
#' adjusted for `LeanMass_g` by default when it is present.
#'
#' A single scan per animal (e.g. on the morning of injury)
#' adjusts for differences between animals in size; it does not
#' follow changes in lean mass during the experiment.
#'
#' @param data Time-series data.
#' @param body_composition Data frame with one row per animal.
#' @param data_id Animal identifier in `data`.
#' @param id_col Animal identifier in `body_composition`. If it
#'   does not match `data_id` values, `subject.id` is tried.
#' @param lean_col,fat_col Lean and fat mass columns (grams).
#'   Guessed from the column names when `NULL`.
#'
#' @return `data` with `LeanMass_g` and/or `FatMass_g`.
#'   Attribute `body_composition_notes`: messages for the user.
#'
#' @export

mt_add_body_composition <- function(
    data,
    body_composition,
    data_id = "Animal",
    id_col = "Animal",
    lean_col = NULL,
    fat_col = NULL
) {

  bc <- as.data.frame(body_composition, stringsAsFactors = FALSE)
  bc <- bc[, nzchar(names(bc)), drop = FALSE]
  notes <- character()

  if (!id_col %in% names(bc)) {
    stop("Body composition file has no column '", id_col, "'.",
         call. = FALSE)
  }

  guess <- guess_body_composition_cols(bc)
  lean_col <- lean_col %||% guess[["lean"]]
  fat_col <- fat_col %||% guess[["fat"]]

  if (!nzchar(lean_col) && !nzchar(fat_col)) {
    stop("No lean or fat mass column found in the body composition ",
         "file. Name them e.g. lean_mass_g and fat_mass_g.", call. = FALSE)
  }

  for (col in c(lean_col, fat_col)) {
    if (nzchar(col) && !col %in% names(bc)) {
      stop("Column '", col, "' not found in the body composition file.",
           call. = FALSE)
    }
  }

  # Match on the animal column, or on subject.id if that fits better.
  ids <- as.character(bc[[id_col]])
  key <- data_id
  if ("subject.id" %in% names(data) &&
      sum(ids %in% as.character(data$subject.id)) >
      sum(ids %in% as.character(data[[data_id]]))) {
    key <- "subject.id"
  }

  if (anyDuplicated(ids)) {
    stop("The body composition file has more than one row for: ",
         paste(utils::head(unique(ids[duplicated(ids)]), 5),
               collapse = ", "),
         ". Use one scan per animal.", call. = FALSE)
  }

  idx <- match(as.character(data[[key]]), ids)

  if (nzchar(lean_col)) data$LeanMass_g <- as.numeric(bc[[lean_col]])[idx]
  if (nzchar(fat_col)) data$FatMass_g <- as.numeric(bc[[fat_col]])[idx]

  animals <- unique(as.character(data[[key]]))
  unmatched <- setdiff(animals, ids)

  notes <- c(notes, paste0(
    "Body composition: ",
    paste(c(if (nzchar(lean_col)) paste0("lean mass from '", lean_col, "'"),
            if (nzchar(fat_col)) paste0("fat mass from '", fat_col, "'")),
          collapse = " and "),
    ", matched on ", key, " (", length(animals) - length(unmatched), " of ",
    length(animals), " animals)."))

  if (length(unmatched)) {
    notes <- c(notes, paste0(
      length(unmatched), " animal(s) have no body composition: ",
      paste(utils::head(unmatched, 10), collapse = ", "),
      if (length(unmatched) > 10) ", ..." else "", "."))
  }

  if (nzchar(lean_col)) {
    lm <- tapply(data$LeanMass_g, data[[key]], `[`, 1)
    if (any(lm < 5 | lm > 60, na.rm = TRUE)) {
      notes <- c(notes, paste(
        "Some lean mass values are outside 5-60 g. Check that the",
        "file is in grams."))
    }
  }

  attr(data, "body_composition_notes") <- notes
  data
}
