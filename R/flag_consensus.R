#' Get consensus across multiple flags
#'
#' @description
#' This function creates a new column representing the consensus across
#' multiple flag columns. The consensus can be computed in two ways:
#' - `"all_true"`: A record passes the consensus (`TRUE`) only if **all**
#'   specified flags are `TRUE`.
#' - `"any_true"`: A record passes the consensus (`TRUE`) if **at least one**
#'   specified flag is `TRUE`.
#'
#' @param occ (data.frame or data.table) a dataset with occurrence records that
#' has been processed by two or more flagging functions.
#' @param flags (character) a string vector with the names of the flags to be
#' used in the consensus evaluation. See Details for available options.
#' @param consensus_rule (character) A string specifying how the consensus
#' should be computed. Options are `"all_true"` (record passes the consensus
#' only when **all** flags are `TRUE`) or `"any_true"` (record passes the
#' consensus when **at least one** flag is `TRUE`). Default is `"all_true"`.
#' @param flag_name (character) name of the column that will store the
#' consensus result. Default is `"consensus_flag"`.
#' @param remove_flag_columns (logical) whether to remove the original flag
#'   columns specified in `flags` from the final output. Default is `FALSE`.
#'
#' @details
#' The following flags are available: correct_country, correct_state,
#' cultivated, fossil, inaturalist, faunabr, florabr, wcvp, iucn, bien,
#' duplicated, thin_geo, thin_env, year, .val, .equ, .zer, .cap, .cen, .sea,
#' .urb, .otl, .gbf, .inst, and .aohi. Flags may be combined from any category
#' (metadata-based, range-based, or thinning-related).
#'
#' @returns
#' The original \code{occ} with an additional logical column defined by
#' `flag_name`, indicating the consensus result based on the selected
#' `consensus_rule`. As with all other flagging functions in RuHere, `TRUE`
#' indicates that the record passed the consensus criterion and is eligible
#' for retention, while `FALSE` indicates it failed and is flagged as
#' potentially problematic.
#'
#' @export
#'
#' @examples
#' # Load example data
#' data("occ_flagged", package = "RuHere")
#'
#' # Get consensus using florabr, wcvp, and iucn flags
#' # Valid (TRUE) only when all flags are TRUE
#' occ_consensus_all <- flag_consensus(occ = occ_flagged,
#'                                     flags = c("florabr", "wcvp", "iucn"),
#'                                     consensus_rule = "all_true")
#' # Valid (TRUE) when at least one flag is TRUE
#' occ_consensus_any <- flag_consensus(occ = occ_flagged,
#'                                     flags = c("florabr", "wcvp", "iucn"),
#'                                     consensus_rule = "any_true")
#'
flag_consensus <- function(occ, flags, consensus_rule = "all_true",
                           flag_name = "consensus_flag",
                           remove_flag_columns = FALSE) {

  ## --- Input validation ------------------------------------------------------

  # occ must be data.frame or data.table
  if (!inherits(occ, c("data.frame", "data.table"))) {
    stop("'occ' must be a data.frame or data.table.", call. = FALSE)
  }

  # Force occ to be a dataframe
  if (inherits(occ, "data.table")) {
    occ <- as.data.frame(occ)
  }

  # flags must be a character vector with at least 2 unique non-NA values
  if (!is.character(flags) || anyNA(flags) || length(unique(flags)) < 2) {
    stop(
      "'flags' must be a character vector with at least two unique, non-NA flag names.",
      call. = FALSE
    )
  }
  flags <- unique(flags)

  # Define allowed flag names
  allowed_flags <- c(
    "correct_country", "correct_state", "cultivated",
    "fossil", "inaturalist", "faunabr", "florabr", "bien",
    "wcvp", "iucn", "duplicated", "thin_geo", "thin_env", "year",
    ".val", ".equ", ".zer", ".cap", ".cen",
    ".sea", ".urb", ".otl", ".gbf", ".inst", ".aohi"
  )

  # Which are invalid?
  invalid_flags <- flags[!flags %in% allowed_flags]
  if (length(invalid_flags) > 0) {
    stop(
      "The following values in 'flags' are not valid flag names: ",
      paste(invalid_flags, collapse = ", "),
      "\nAllowed flags are: ", paste(allowed_flags, collapse = ", "),
      call. = FALSE
    )
  }

  # Add '_flag' suffix for applicable columns
  to_paste <- c("florabr", "faunabr", "wcvp", "iucn", "bien", "cultivated",
                "inaturalist", "duplicated", "thin_geo", "thin_env", "year",
                "fossil")

  flags[flags %in% to_paste] <- paste0(flags[flags %in% to_paste], "_flag")

  # Check that all flag columns exist in occ
  missing_flags <- flags[!flags %in% names(occ)]
  if (length(missing_flags) > 0) {
    stop(
      "The following flags do not exist in 'occ': ",
      paste(missing_flags, collapse = ", "),
      call. = FALSE
    )
  }

  # Ensure all flag columns are logical
  non_logical <- flags[!vapply(occ[flags], is.logical, logical(1))]
  if (length(non_logical) > 0) {
    stop(
      "The following flag columns in 'occ' are not logical: ",
      paste(non_logical, collapse = ", "),
      call. = FALSE
    )
  }

  # consensus_rule must be valid
  valid_rules <- c("all_true", "any_true")
  if (!is.character(consensus_rule) || length(consensus_rule) != 1 ||
      is.na(consensus_rule) || !consensus_rule %in% valid_rules) {
    stop(
      "'consensus_rule' must be one of: ",
      paste(valid_rules, collapse = ", "),
      call. = FALSE
    )
  }

  # flag_name must be a single non-NA, non-empty character string
  if (!is.character(flag_name) || length(flag_name) != 1 ||
      is.na(flag_name) || !nzchar(flag_name)) {
    stop("'flag_name' must be a single non-empty character string.", call. = FALSE)
  }

  # Avoid overwriting existing columns
  if (flag_name %in% names(occ)) {
    stop(
      "The column name specified in 'flag_name' already exists in 'occ'. ",
      "Choose a different name.",
      call. = FALSE
    )
  }

  # remove_flag_columns must be a single non-NA logical value
  if (!is.logical(remove_flag_columns) || length(remove_flag_columns) != 1 ||
      is.na(remove_flag_columns)) {
    stop("'remove_flag_columns' must be TRUE or FALSE.", call. = FALSE)
  }

  ## --- Apply consensus (vectorized) ------------------------------------------

  if (consensus_rule == "all_true") {
    consensus <- Reduce(`&`, occ[flags])
  } else {
    consensus <- Reduce(`|`, occ[flags])
  }

  # Add new column
  occ[[flag_name]] <- consensus

  # Optionally remove original flag columns
  if (remove_flag_columns) {
    occ[flags] <- NULL
  }

  return(occ)
}
