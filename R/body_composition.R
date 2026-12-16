# ============================================================
# body_composition.R
# metaboTypeR
#
# Lean and fat mass (DEXA, EchoMRI, ...) as per-animal
# covariates, from a separate file or from metadata columns.
# ============================================================


#' Read a Body Composition File
#'
#' Read a DEXA or EchoMRI export (.csv) into one row per animal.
#' Exports often have two header rows: a measure on the first
#' row spanning several columns (e.g. "Lean (g)") and a
#' timepoint on the second (e.g. "Pre", "Post"). These are
#' combined into one name per column, such as "Lean (g) Pre".
#' Files with a single header row are read as they are.
#'
#' @param file Path to a .csv file.
#'
#' @return A data frame. Attribute `timepoints`: the timepoint
#'   labels found in a second header row, if any.
#'
#' @export

mt_read_body_composition <- function(file) {

  raw <- utils::read.csv(file, header = FALSE, check.names = FALSE,
                         stringsAsFactors = FALSE, colClasses = "character",
                         fileEncoding = "UTF-8-BOM", na.strings = character())
  raw[] <- lapply(raw, trimws)

  two_rows <- FALSE

  if (nrow(raw) >= 3) {
    r1 <- unlist(raw[1, ])
    r2 <- unlist(raw[2, ])
    r1_numeric <- suppressWarnings(!is.na(as.numeric(r1[nzchar(r1)])))
    r2_numeric <- suppressWarnings(!is.na(as.numeric(r2[nzchar(r2)])))
    sub <- r2[nzchar(r1) & nzchar(r2)]
    # second row repeats labels (Pre, Post, ...) under spanning
    # first-row labels, and neither row is data
    two_rows <- any(!nzchar(r1)) && sum(nzchar(r1)) >= 1 &&
      anyDuplicated(r2[nzchar(r2)]) > 0 &&
      !any(r1_numeric) && mean(r2_numeric) < 0.5 && length(sub) >= 1
  }

  if (two_rows) {
    top <- r1
    for (i in seq_along(top)) {
      if (!nzchar(top[i]) && i > 1 && nzchar(top[i - 1]) &&
          nzchar(r2[i])) top[i] <- top[i - 1]
    }
    nm <- ifelse(nzchar(top) & nzchar(r2), paste(top, r2),
                 ifelse(nzchar(r2), r2, top))
    data <- raw[-(1:2), , drop = FALSE]
    times <- unique(r2[nzchar(r2) & r2 %in% r2[duplicated(r2)] &
                         nzchar(top) & top != r2])
  } else {
    nm <- unlist(raw[1, ])
    data <- raw[-1, , drop = FALSE]
    times <- character()
  }

  nm[!nzchar(nm)] <- paste0("V", which(!nzchar(nm)))
  names(data) <- make.unique(nm, sep = "_")
  data <- data[rowSums(data != "" & !is.na(data)) > 0, , drop = FALSE]
  data[] <- lapply(data, function(x) {
    x[x == ""] <- NA
    utils::type.convert(x, as.is = TRUE)
  })
  rownames(data) <- NULL
  attr(data, "timepoints") <- times
  data
}


# Guess lean and fat mass columns (grams, not percentages) from
# their names, preferring a baseline timepoint ("Pre",
# "baseline") when a file has several.

guess_body_composition_cols <- function(data, timepoint = NULL) {

  numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]
  not_pct <- !grepl("%|pct|percent", numeric_cols, ignore.case = TRUE)

  lean <- numeric_cols[not_pct &
                         grepl("lean|ffm|fat.?free", numeric_cols,
                               ignore.case = TRUE)]
  fat <- numeric_cols[not_pct &
                        grepl("(^|[^a-z])fat([^a-z]|$)|fat.?mass|^fat",
                              numeric_cols, ignore.case = TRUE) &
                        !grepl("free", numeric_cols, ignore.case = TRUE)]

  pick <- function(x) {
    if (!length(x)) return("")
    tp <- if (!is.null(timepoint) && nzchar(timepoint)) {
      paste0("(^|[^a-z])", timepoint, "([^a-z]|$)")
    } else "(^|[^a-z])(pre|baseline|base|day.?0|d0)([^a-z]|$)"
    hit <- x[grepl(tp, x, ignore.case = TRUE)]
    if (length(hit)) return(hit[1])
    grams <- x[grepl("\\(g\\)|_g$|grams|mass", x, ignore.case = TRUE)]
    if (length(grams)) grams[1] else x[1]
  }

  c(lean = pick(lean), fat = pick(fat))
}


# Column of a body composition table whose values best match
# the animal identifiers in the data.

guess_body_composition_id <- function(bc, ids) {
  ids <- as.character(ids)
  hits <- vapply(bc, function(x) {
    sum(unique(as.character(x)) %in% ids)
  }, numeric(1))
  if (!length(hits) || max(hits) == 0) return(NULL)
  names(bc)[which.max(hits)]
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
#' @param id_col Animal identifier in `body_composition`. Values
#'   are matched to `data_id` or to `subject.id`, whichever fits
#'   better. If the column is missing or nothing matches, the
#'   column whose values best match is used.
#' @param lean_col,fat_col Lean and fat mass columns (grams).
#'   Guessed from the column names when `NULL`: percentage
#'   columns are skipped, and a baseline timepoint is preferred.
#' @param timepoint Timepoint label to prefer when guessing
#'   columns (e.g. `"Pre"`); by default "Pre"/"baseline".
#'   Files with two header rows are read with
#'   [mt_read_body_composition()].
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
    fat_col = NULL,
    timepoint = NULL
) {

  bc <- as.data.frame(body_composition, stringsAsFactors = FALSE)
  bc <- bc[, nzchar(names(bc)), drop = FALSE]
  notes <- character()

  data_ids <- c(as.character(data[[data_id]]),
                if ("subject.id" %in% names(data)) {
                  as.character(data$subject.id)
                })

  if (is.null(id_col) || !nzchar(id_col) || !id_col %in% names(bc) ||
      !any(as.character(bc[[id_col]]) %in% data_ids)) {
    found <- guess_body_composition_id(bc, data_ids)
    if (is.null(found)) {
      stop("No column of the body composition file matches the ",
           "animal IDs (", data_id,
           if ("subject.id" %in% names(data)) " or subject.id", ").",
           call. = FALSE)
    }
    if (!is.null(id_col) && nzchar(id_col)) {
      notes <- c(notes, paste0("Animal IDs matched using column '", found,
                               "' (not '", id_col, "')."))
    }
    id_col <- found
  }

  guess <- guess_body_composition_cols(bc, timepoint)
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
