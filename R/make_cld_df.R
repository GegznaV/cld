#' Make a data frame with compact letter display (internal)
#'
#' Computes a compact letter display (CLD) of statistically significant
#' differences in pairwise comparisons and outputs the results as a data frame.
#' This is an internal workhorse function that powers all the various `make_cld()`
#' methods. It handles the actual computation of letter assignments based on
#' significant differences, using the algorithm from [multcompView::multcompLetters()].
#'
#' @param formula An optional formula specifying the relationship between p-values
#'   and comparisons (e.g., `p_value ~ comparison`). When provided, `data` must
#'   also be supplied.
#' @param data A data frame containing the comparison data when using formula interface.
#'   Required when `formula` is provided.
#' @param comparison Character vector of comparison labels (e.g., "A-B", "A-C").
#'   Each element should specify a pair of groups being compared, separated by
#'   a delimiter (typically "-").
#' @param p_value Numeric vector of p-values corresponding to each comparison.
#'   Must be the same length as `comparison`.
#' @param threshold Numeric value between 0 and 1. The significance threshold
#'   (alpha level) for determining significant differences. Comparisons with
#'   p-values below this threshold are marked as significant. Default is 0.05.
#' @param na_action How to handle missing p-values: `"error"` (default),
#'   `"omit"` the comparison with a warning, or `"not_significant"` to
#'   explicitly assume the comparison is not significant. The latter is a
#'   user-supplied assumption, not a conclusion from the missing test result.
#' @param incomplete What to do when some group pairs were not compared:
#'   `"warn"` (default), `"error"`, `"one_vs_all"` for an explicitly selected
#'   control group compared with every other group, or `"partial"` to accept
#'   another incomplete comparison set.
#' @param control_group Required with `incomplete = "one_vs_all"`; the group
#'   compared with every other group.
#' @param print_comp Logical. If `TRUE`, prints the comparison names. Default is `FALSE`.
#' @param remove_space Logical. If `TRUE`, removes spaces from comparison strings.
#'   Default is `TRUE`.
#' @param remove_equal Logical. If `TRUE`, removes equal signs from comparison strings.
#'   Default is `TRUE`.
#' @param swap_colon Logical. If `TRUE`, replaces colons with hyphens in comparison strings.
#'   Default is `TRUE`.
#' @param swap_vs Logical. If `TRUE`, replaces "vs" with hyphens in comparison strings.
#'   Default is `FALSE`.
#' @param reversed Logical. Passed to [multcompView::multcompLetters()]. If `TRUE`,
#'   reverses the letter ordering. Default is `FALSE`.
#' @param swap_compared_names Logical. If `TRUE`, group names are swapped
#'   from "2-1" or "second-first" to "1-2" or "first-second" in the comparison strings.
#'   This may lead to different ordering of CLD letters and compared groups,
#'   but doesn't affect the statistical interpretation. Default is `FALSE`.
#' @param quiet_hyphen_warning Logical. If `FALSE`, report when temporary group
#'   identifiers are used for hyphenated names. Default is `TRUE`.
#' @param sep Character. Custom separator for comparison strings. Default is `"-"`.
#'   Use this when your group names contain hyphens. For example, use `sep = ":"` or
#'   `sep = ";"`. Only applies when `comparison` is provided (not when using `gr1`/`gr2`).
#' @param gr1 Character vector of first group names in each comparison. Used internally
#'   as an alternative to the `comparison` parameter for better hyphen handling.
#' @param gr2 Character vector of second group names in each comparison. Used internally
#'   as an alternative to the `comparison` parameter for better hyphen handling.
#' @param ... Additional arguments (currently unused, reserved for future extensions).
#'
#' @return A data frame of class `c("cld_object", "data.frame")` with columns:
#' * `group` - Character. The names of the groups extracted from the comparisons
#' * `cld` - Character. Compact letter display for each group
#' * `spaced_cld` - Character. Monospaced version of the CLD (spaces replaced
#'   with underscores for alignment)
#'
#' @note
#' This function is inspired by and based on code from [rcompanion::cldList()]
#' in the **rcompanion** package by Salvatore Mangiafico. The underlying
#' letter-assignment algorithm is implemented in [multcompView::multcompLetters()].
#'
#' @noRd
#' @keywords internal
make_cld_df <- function(
  formula      = NULL,
  data         = NULL,
  comparison   = NULL,
  p_value      = NULL,
  gr1          = NULL,
  gr2          = NULL,
  threshold    = 0.05,
  print_comp   = FALSE,
  remove_space = TRUE,
  remove_equal = TRUE,
  swap_colon   = TRUE,
  swap_vs      = FALSE,
  reversed     = FALSE,
  swap_compared_names = FALSE,
  quiet_hyphen_warning = TRUE,
  na_action    = c("error", "omit", "not_significant"),
  incomplete   = c("warn", "error", "one_vs_all", "partial"),
  control_group = NULL,
  sep          = "-",
  ...
) {
  na_action <- match.arg(na_action)
  incomplete <- match.arg(incomplete)
  checkmate::assert_string(control_group, min.chars = 1, null.ok = TRUE)
  if (!is.null(control_group) && incomplete != "one_vs_all") {
    stop("control_group can only be used with incomplete = 'one_vs_all'.",
         call. = FALSE)
  }

  # Extract variables from formula if provided
  if (!is.null(formula)) {
    p_value    <- data[[all.vars(formula[[2]])[1]]]
    comparison <- data[[all.vars(formula[[3]])[1]]]
  }

  # Handle case where gr1 and gr2 are provided instead of comparison
  group_map <- NULL
  display_comparison <- NULL
  scope_gr1 <- NULL
  scope_gr2 <- NULL

  if (!is.null(gr1) && !is.null(gr2)) {
    gr1 <- as.character(gr1)
    gr2 <- as.character(gr2)
    scope_gr1 <- gr1
    scope_gr2 <- gr2
    all_groups <- unique(c(gr1, gr2))
    if (has_hyphens_in_names(all_groups)) {
      if (!quiet_hyphen_warning) {
        message(
          "Group names contain hyphens ('-'), which conflict with the comparison separator.\n",
          "Temporary group identifiers are used for processing; ",
          "original names are restored in the output."
        )
      }

      display_comparison <- if (swap_compared_names) {
        paste0(gr2, "-", gr1)
      } else {
        paste0(gr1, "-", gr2)
      }
      ids <- paste0("G", seq_along(all_groups))
      group_map <- stats::setNames(all_groups, ids)
      gr1 <- ids[match(gr1, all_groups)]
      gr2 <- ids[match(gr2, all_groups)]
    }

    # Create comparison strings from gr1 and gr2 - ALWAYS use hyphen for multcompLetters
    comparison <- paste0(gr1, "-", gr2)
  } else if (!is.null(comparison) && sep != "-") {
    # If we have comparison strings with a custom separator, convert them to use hyphens
    # Split on custom separator, reassemble with hyphens
    comparison <- gsub(sep, "-", comparison, fixed = TRUE)
  }

  if (!is.numeric(p_value) || is.complex(p_value) || !is.null(dim(p_value))) {
    stop("p-values must be supplied as a real numeric vector.", call. = FALSE)
  }
  if (length(p_value) != length(comparison)) {
    stop("The number of p-values must match the number of comparisons.",
         call. = FALSE)
  }
  if (any(is.nan(p_value)) || any(is.infinite(p_value))) {
    stop("p-values must be finite numbers or NA.", call. = FALSE)
  }
  if (any(p_value < 0 | p_value > 1, na.rm = TRUE)) {
    stop("p-values must be between 0 and 1.", call. = FALSE)
  }

  missing_p <- is.na(p_value)
  if (any(missing_p)) {
    if (na_action == "error") {
      stop(
        "p-values contain NA. Set na_action = 'omit' or ",
        "na_action = 'not_significant' to choose how to handle them.",
        call. = FALSE
      )
    }
    if (na_action == "omit") {
      warning(
        sum(missing_p), " comparison",
        if (sum(missing_p) == 1L) " was" else "s were",
        " omitted because the p-value is missing.",
        call. = FALSE
      )
      comparison <- comparison[!missing_p]
      p_value <- p_value[!missing_p]
      if (!is.null(scope_gr1)) {
        scope_gr1 <- scope_gr1[!missing_p]
        scope_gr2 <- scope_gr2[!missing_p]
      }
      if (!is.null(display_comparison)) {
        display_comparison <- display_comparison[!missing_p]
      }
      if (length(p_value) == 0L) {
        stop("No comparisons with non-missing p-values remain.", call. = FALSE)
      }
    } else {
      p_value[missing_p] <- 1
    }
  }

  # Clean up comparison strings (only apply these if not already processed gr1/gr2)
  if (is.null(gr1) && is.null(gr2)) {
    if (remove_space) {
      comparison <- gsub(" ", "", comparison)
    }
    if (remove_equal) {
      comparison <- gsub("=", "", comparison)
    }
    if (swap_colon) {
      comparison <- gsub(":", "-", comparison)
    }
    if (swap_vs) {
      comparison <- gsub("vs", "-", comparison)
    }
  }
  
  # Check for problematic separators in comparison strings (formula method case)
  # Only relevant when we DON'T have gr1/gr2 (which handle hyphens automatically)
  if (is.null(gr1) && is.null(gr2) && !is.null(comparison)) {
    # After cleaning, check if any comparison has multiple hyphens
    # This suggests hyphens within group names (after conversion to hyphen separator)
    hyphen_counts <- vapply(gregexpr("-", comparison, fixed = TRUE), 
                           function(x) sum(x > 0), integer(1))
    
    if (any(hyphen_counts > 1)) {
      # Detected multiple hyphens - this is problematic
      warning(
        "Comparison strings contain multiple hyphens, which may indicate group names ",
        "with hyphens or other special characters.\n",
        "The formula method cannot reliably distinguish separator hyphens from hyphens ",
        "within group names.\n",
        "This may produce incorrect results.\n\n",
        "Recommended solutions:\n",
        "1. Use the data.frame method with gr1_col and gr2_col parameters\n",
        "2. Use two-variable formula: p_value ~ group1 + group2\n",
        "3. Try a different separator that doesn't appear in group names\n\n",
        "See ?make_cld section 'Handling Group Names with Hyphens' for details.",
        call. = FALSE
      )
    }
  }

  # Swap group order in comparisons if requested
  if (swap_compared_names) {
    part_1 <- sub("-.*$", "", comparison)
    part_2 <- sub("^.*?-", "", comparison)
    comparison <- paste0(part_2, "-", part_1)
  }

  keep <- deduplicate_pairwise_comparisons(comparison, p_value)
  comparison <- comparison[keep]
  p_value <- p_value[keep]
  if (!is.null(scope_gr1)) {
    scope_gr1 <- scope_gr1[keep]
    scope_gr2 <- scope_gr2[keep]
  }
  if (!is.null(display_comparison)) {
    display_comparison <- display_comparison[keep]
  }
  significant_difference <- p_value < threshold

  scope_info <- check_comparison_scope(
    comparison = comparison,
    gr1 = scope_gr1,
    gr2 = scope_gr2,
    incomplete = incomplete,
    control_group = control_group
  )

  # Name the significant differences vector
  names(significant_difference) <- comparison

  # Optionally print comparisons
  if (print_comp) {
    Y <- data.frame(Comparisons = if (is.null(display_comparison)) {
      names(significant_difference)
    } else {
      display_comparison
    })
    cat("\n\n")
    print(Y)
    cat("\n\n")
  }

  # Generate compact letter display
  MCL <- multcompView::multcompLetters(significant_difference, reversed = reversed)

  regular_cld <- as.character(MCL$Letters)
  spaced_cld  <- as.character(MCL$monospacedLetters)

  # Use regular CLD if monospaced is not available
  if (is.null(MCL$monospacedLetters)) {
    spaced_cld <- regular_cld
  }

  # Build result data frame
  res <- data.frame(
    group            = names(MCL$Letters),
    cld              = regular_cld,
    spaced_cld       = gsub(" ", "_", spaced_cld),
    stringsAsFactors = FALSE
  )

  # Map group names if a mapping is provided
  if (!is.null(group_map)) {
    res$group <- unname(group_map[res$group])
  }
  attr(res, "comparison_scope") <- scope_info$scope
  attr(res, "n_tested_pairs") <- scope_info$n_tested
  attr(res, "n_possible_pairs") <- scope_info$n_possible
  if (!is.null(scope_info$control_group)) {
    attr(res, "control_group") <- scope_info$control_group
  }

  # Store metadata as attributes
  attr(res, "alpha") <- threshold
  attr(res, "n_comparisons") <- length(comparison)
  attr(res, "n_significant") <- sum(significant_difference, na.rm = TRUE)

  structure(res, class = c("cld_object", class(res)))
}
