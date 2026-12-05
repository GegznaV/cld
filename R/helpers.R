# Helper function: Extract data from formula --------------------------------
#
#' Extract data from formula
#'
#' Internal helper function to extract data from a formula object,
#' using either the provided data or the formula's environment.
#' This function wraps [stats::model.frame()] and handles the case where
#' data is not explicitly provided by using the formula's environment.
#'
#' @param formula An R formula object specifying the model structure.
#' @param data Optional data frame containing the variables in the formula.
#'   If `NULL`, the formula's environment is used to find the variables.
#' @param ... Additional arguments passed to [stats::model.frame()].
#'
#' @return A data frame extracted using [stats::model.frame()] containing
#'   the variables referenced in the formula.
#'
#' @importFrom stats model.frame
#'
#' @noRd
#' @keywords internal
extract_data <- function(formula, data = NULL, ...) {
  if (is.null(data)) {
    data <- rlang::f_env(formula)
  }
  stats::model.frame(formula, data, ...)
}

check_comparison_scope <- function(
  comparison, gr1 = NULL, gr2 = NULL,
  incomplete, control_group = NULL
) {
  if (!is.null(gr1) && !is.null(gr2)) {
    left <- as.character(gr1)
    right <- as.character(gr2)
  } else {
    parts <- strsplit(comparison, "-", fixed = TRUE)
    can_parse <- !anyNA(comparison) &&
      all(vapply(parts, length, integer(1)) == 2L) &&
      all(vapply(parts, function(x) all(nzchar(x)), logical(1)))
    if (!can_parse) {
      if (incomplete == "error") {
        stop(
          "Cannot verify comparison coverage from these labels; ",
          "supply separate group columns.",
          call. = FALSE
        )
      }
      if (incomplete == "one_vs_all") {
        stop(
          "The one_vs_all mode requires separately identifiable group names.",
          call. = FALSE
        )
      }
      return(list(
        scope = if (incomplete == "partial") "partial" else "unknown",
        n_tested = length(comparison),
        n_possible = NA_integer_,
        control_group = NULL
      ))
    }
    left <- vapply(parts, `[`, character(1), 1)
    right <- vapply(parts, `[`, character(1), 2)
  }

  groups <- unique(c(left, right))
  if (length(groups) < 2L || anyNA(groups) || any(!nzchar(groups))) {
    stop("Comparisons must identify at least two non-empty groups.",
         call. = FALSE)
  }

  left_index <- match(left, groups)
  right_index <- match(right, groups)
  if (any(left_index == right_index)) {
    stop("Each comparison must involve two distinct groups.", call. = FALSE)
  }
  pair_keys <- paste(
    pmin(left_index, right_index),
    pmax(left_index, right_index),
    sep = ":"
  )
  pair_keys <- unique(pair_keys)
  n_possible <- length(groups) * (length(groups) - 1L) / 2L
  n_tested <- length(pair_keys)

  if (n_tested == n_possible) {
    if (incomplete == "one_vs_all") {
      stop("The one_vs_all mode requires an incomplete all-vs-one comparison set.",
           call. = FALSE)
    }
    return(list(
      scope = "all_pairs",
      n_tested = n_tested,
      n_possible = n_possible,
      control_group = NULL
    ))
  }

  degrees <- tabulate(c(left_index, right_index), nbins = length(groups))
  hubs <- which(degrees == length(groups) - 1L)
  is_one_vs_all <- length(groups) > 2L && length(hubs) == 1L &&
    all(degrees[-hubs] == 1L) && n_tested == length(groups) - 1L
  selected_control <- NULL

  if (incomplete == "error") {
    stop(
      "Only ", n_tested, " of ", n_possible,
      " pairwise comparisons were supplied; untested pairs are unknown.",
      call. = FALSE
    )
  }
  if (incomplete == "one_vs_all") {
    checkmate::assert_string(control_group, min.chars = 1)
    selected_control <- match(control_group, groups)
    expected_keys <- paste(
      pmin(selected_control, seq_along(groups)[-selected_control]),
      pmax(selected_control, seq_along(groups)[-selected_control]),
      sep = ":"
    )
    if (is.na(selected_control) || !is_one_vs_all ||
        !setequal(pair_keys, expected_keys)) {
      stop(
        "The one_vs_all mode requires exactly one comparison between ",
        "control_group and every other group.",
        call. = FALSE
      )
    }
    return(list(
      scope = "one_vs_all",
      n_tested = n_tested,
      n_possible = n_possible,
      control_group = control_group
    ))
  }
  if (incomplete == "partial") {
    return(list(
      scope = "partial",
      n_tested = n_tested,
      n_possible = n_possible,
      control_group = NULL
    ))
  }

  if (is_one_vs_all) {
    selected_control <- groups[hubs]
    warning(
      "Only group '", selected_control,
      "' was compared with all remaining groups; other pairs were not tested.",
      call. = FALSE
    )
    scope <- "one_vs_all"
  } else {
    warning(
      "Only ", n_tested, " of ", n_possible,
      " pairwise comparisons were supplied; untested pairs are unknown.",
      call. = FALSE
    )
    scope <- "partial"
  }

  list(
    scope = scope,
    n_tested = n_tested,
    n_possible = n_possible,
    control_group = selected_control
  )
}

deduplicate_pairwise_comparisons <- function(comparison, p_value) {
  if (anyNA(comparison) || any(!nzchar(comparison))) {
    stop("Comparison labels must be non-empty and non-missing.",
         call. = FALSE)
  }
  parts <- strsplit(comparison, "-", fixed = TRUE)
  can_parse <- !anyNA(comparison) &&
    all(vapply(parts, length, integer(1)) == 2L) &&
    all(vapply(parts, function(x) all(nzchar(x)), logical(1)))

  if (can_parse) {
    groups <- unique(unlist(parts, use.names = FALSE))
    left <- vapply(parts, `[`, character(1), 1)
    right <- vapply(parts, `[`, character(1), 2)
    left_index <- match(left, groups)
    right_index <- match(right, groups)
    keys <- paste(pmin(left_index, right_index), pmax(left_index, right_index),
                  sep = ":")
  } else {
    left <- comparison
    right <- comparison
    keys <- comparison
  }

  unique_keys <- unique(keys)
  keep <- integer(length(unique_keys))
  for (i in seq_along(unique_keys)) {
    indices <- which(keys == unique_keys[i])
    values <- p_value[indices]
    if (any(values != values[1])) {
      stop(
        "Conflicting p-values were supplied for the same pair ('",
        left[indices[1]], "' and '", right[indices[1]], "').",
        call. = FALSE
      )
    }
    keep[i] <- indices[1]
  }

  keep
}

square_pval_matrix_to_df <- function(x) {
  if (!is_square_matrix(x)) {
    stop("This function works with square matrices only.", call. = FALSE)
  }
  if (is.null(rownames(x)) || is.null(colnames(x)) ||
      anyNA(rownames(x)) || anyNA(colnames(x)) ||
      any(!nzchar(rownames(x))) || any(!nzchar(colnames(x))) ||
      anyDuplicated(rownames(x)) || anyDuplicated(colnames(x))) {
    stop("Matrix must have unique, non-empty row and column names.",
         call. = FALSE)
  }
  if (!identical(rownames(x), colnames(x))) {
    stop("Matrix is square but its column and row names do not match.",
         call. = FALSE)
  }

  indices <- which(lower.tri(x))
  row_indices <- row(x)[indices]
  col_indices <- col(x)[indices]
  lower <- x[indices]
  upper <- x[cbind(col_indices, row_indices)]

  if (any(is.nan(lower)) || any(is.nan(upper))) {
    stop("Matrix p-values must not contain NaN.", call. = FALSE)
  }

  both_present <- !is.na(lower) & !is.na(upper)
  if (any(both_present) &&
      !isTRUE(all.equal(
        lower[both_present], upper[both_present],
        tolerance = 1e-8, check.attributes = FALSE
      ))) {
    stop(
      "Matrix must be symmetric for pairs present in both triangles.",
      call. = FALSE
    )
  }

  p_values <- lower
  lower_missing <- is.na(lower)
  p_values[lower_missing] <- upper[lower_missing]

  data.frame(
    gr1 = colnames(x)[col_indices],
    gr2 = rownames(x)[row_indices],
    p_values = p_values,
    stringsAsFactors = FALSE
  )
}

# Helper function: Check if matrix is square --------------------------------
#
#' Check if matrix is square
#'
#' Internal helper function to check if a matrix has equal number of rows and columns.
#'
#' @param x A matrix.
#'
#' @return Logical value: `TRUE` if the matrix is square, `FALSE` otherwise.
#'
#' @note Adapted from **matrixcalc** package version 1.0-3.
#'
#' @noRd
#' @keywords internal
is_square_matrix <- function(x) {
  is.matrix(x) && nrow(x) == ncol(x)
}


# Helper function: Check if matrix is symmetric -----------------------------
#
#' Check if matrix is symmetric
#'
#' Internal helper function to check if a matrix is symmetric (equal to its transpose).
#' The matrix must be square and numeric. A symmetric matrix satisfies the condition
#' that `x[i,j] == x[j,i]` for all i and j.
#'
#' @param x A numeric matrix to be checked for symmetry.
#'
#' @return Logical value: `TRUE` if the matrix is symmetric, `FALSE` otherwise.
#'
#' @note This function will throw an error if the matrix is not square.
#'
#' @noRd
#' @keywords internal
is_symmetric_matrix <- function(x) {
  checkmate::assert_matrix(x, mode = "numeric")
  if (!is_square_matrix(x)) {
    stop("Matrix is not square", call. = FALSE)
  }
  all(x == t(x))
}


# Helper function: Detect hyphens in group names ----------------------------
#
#' Detect if group names contain hyphens
#'
#' Internal helper function to check if any group names contain hyphens,
#' which would conflict with the hyphen separator used by multcompView.
#'
#' @param group_names Character vector of group names.
#'
#' @return Logical value: `TRUE` if any group name contains a hyphen, `FALSE` otherwise.
#'
#' @noRd
#' @keywords internal
has_hyphens_in_names <- function(group_names) {
  any(grepl("-", group_names, fixed = TRUE))
}


# Helper function: Find suitable replacement for hyphens --------------------
#
#' Find a suitable replacement character for hyphens
#'
#' Internal helper function to find a character that can replace hyphens
#' in group names without causing conflicts. Tries multiple replacement
#' characters in priority order.
#'
#' @param group_names Character vector of group names.
#'
#' @return Character string with the replacement character.
#'   Priority order:
#'   1. underscore "_"
#'   2. en-dash "–" (U+2013)
#'   3. em-dash "—" (U+2014)
#'   4. semicolon ";"
#'   5. colon ":"
#'   6. vertical bar "|"
#'   7. Error if all are present
#'
#' @noRd
#' @keywords internal
find_hyphen_replacement <- function(group_names) {
  # List of replacement candidates in priority order
  candidates <- list(
    list(char = "_", name = "underscore"),
    list(char = "\u2013", name = "en-dash"),
    list(char = "\u2014", name = "em-dash"),
    list(char = ";", name = "semicolon"),
    list(char = ":", name = "colon"),
    list(char = "|", name = "vertical bar")
  )
  
  # Find the first candidate not present in group names
  for (candidate in candidates) {
    if (!any(grepl(candidate$char, group_names, fixed = TRUE))) {
      return(candidate$char)
    }
  }
  
  # If all candidates are present, we can't proceed safely
  stop(
    "Group names contain hyphens ('-'), but all replacement characters ",
    "(underscore, en-dash, em-dash, semicolon, colon, vertical bar) ",
    "are already present in the names. ",
    "Cannot automatically replace hyphens. ",
    "Please manually replace hyphens in group names with a unique character.",
    call. = FALSE
  )
}


# Helper function: Replace hyphens in group names ---------------------------
#
#' Replace hyphens in group names with alternative separator
#'
#' Internal helper function to replace hyphens in group names with an
#' alternative character that won't conflict with the comparison separator.
#'
#' @param group_names Character vector of group names.
#' @param replacement Character string to use as replacement. If NULL,
#'   automatically determines the best replacement.
#'
#' @return List with:
#'   * `names` - Character vector with hyphens replaced
#'   * `replacement` - Character string that was used for replacement
#'   * `had_hyphens` - Logical indicating if replacement was performed
#'
#' @noRd
#' @keywords internal
replace_hyphens_in_names <- function(group_names, replacement = NULL) {
  if (!has_hyphens_in_names(group_names)) {
    return(list(
      names = group_names,
      replacement = NULL,
      had_hyphens = FALSE
    ))
  }

  if (is.null(replacement)) {
    replacement <- find_hyphen_replacement(group_names)
  }

  new_names <- gsub("-", replacement, group_names, fixed = TRUE)

  list(
    names = new_names,
    replacement = replacement,
    had_hyphens = TRUE
  )
}


# Helper function: Restore hyphens in group names ---------------------------
#
#' Restore hyphens in group names
#'
#' Internal helper function to restore original hyphens in group names
#' after CLD generation.
#'
#' @param group_names Character vector of group names with replacements.
#' @param replacement Character string that was used to replace hyphens.
#'
#' @return Character vector with original hyphens restored.
#'
#' @noRd
#' @keywords internal
restore_hyphens_in_names <- function(group_names, replacement) {
  if (is.null(replacement)) {
    return(group_names)
  }
  gsub(replacement, "-", group_names, fixed = TRUE)
}
