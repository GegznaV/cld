# Documentation Tagging System
# =============================
# This package uses a comprehensive tagging system for automatic organization:
#
# @concept tags (for pkgdown automatic grouping):
#   - main_functions: Primary user-facing functions (make_cld)
#   - helper_functions: Utility functions (pval_matrix_to_df, as_cld)
#   - output_methods: Print and display methods
#   - cld_object_methods: Methods for cld_object class
#
# @family tags (for "See Also" cross-references):
#   - Provide automatic cross-referencing between related functions
#   - Create "See Also" sections in documentation
#
# @keywords tags (for R CMD check and documentation categorization):
#   - htest: Statistical hypothesis testing functions
#   - manip: Data manipulation functions
#   - print: Print methods
#
# =============================

#' Make a compact letter display (CLD) for pair-wise comparisons
#'
#' Creates a compact letter display for results of pair-wise comparisons
#' (e.g., ANOVA post-hoc tests, Kruskal-Wallis post-hoc tests, and others).
#' Groups that share the same letter are not significantly different from each other.
#' This provides a visual summary of which groups differ significantly, commonly used
#' in agricultural, biological, and statistical reporting.
#'
#' @param obj Object with pair-wise comparisons (e.g., post-hoc test results).
#'   Currently supported object classes:
#'   * `PMCMR` - from packages **PMCMR** and **PMCMRplus**
#'   * `pairwise.htest` - from base R (e.g., `pairwise.t.test`, `pairwise.wilcox.test`)
#'   * `data.frame` - with comparison results from packages like **rstatix** (e.g., `games_howell_test`, `tukey_hsd`).
#'     Requires `gr1_col`, `gr2_col`, `p_val_col` specification.
#'   * `PostHocTest` - from package **DescTools** (e.g., `ConoverTest`, `DunnettTest`)
#'   * `DunnTest` - from package **DescTools**
#'   * `matrix` - square matrices of p-values, either symmetric or triangular
#'   * `formula` - interface for data frames
#'   * `pairwise_pval_df` - output from [pval_matrix_to_df()]
#'
#' @param ... Further arguments passed to internal methods. These may include:
#'   * `reversed` - Logical. If `TRUE`, reverses the letter ordering (default: `FALSE`)
#'   * `swap_compared_names` - Logical. If `TRUE`, swaps group order in comparisons (default: `FALSE`)
#'   * `print_comp` - Logical. If `TRUE`, prints comparison names (default: `FALSE`)
#'   * `quiet_hyphen_warning` - Logical. Default `TRUE` silently handles group names
#'     containing hyphens when the groups are available separately. Set to `FALSE`
#'     to receive an informational message.
#'   * `na_action` - How to handle missing p-values: `"error"` (default),
#'     `"omit"` with a warning, or `"not_significant"` to explicitly assume
#'     missing comparisons are not significant.
#'   * `incomplete` - How to handle untested group pairs: `"warn"` (default),
#'     `"error"`, `"one_vs_all"` for a specified control group, or `"partial"`
#'     to explicitly accept another incomplete comparison set.
#'   * `control_group` - Required with `incomplete = "one_vs_all"`.
#'
#' @param data A data frame with p-values and names of comparisons. This argument
#'   is required when `obj` is a formula. The data frame should contain at least
#'   two columns: one for p-values and one for comparison labels. See examples for details.
#'
#' @param formula An R model [stats::formula()] with two possible formats:
#'   * **Two-variable formula** (recommended): `p_value ~ group1 + group2` where
#'     `group1` and `group2` are separate columns containing group names. This format
#'     automatically handles hyphens in group names.
#'   * **Single-variable formula**: `p_value ~ Comparison` where `Comparison` is a
#'     column with pre-formatted comparison strings (e.g., "A-B", "A-C"). This format
#'     has limitations with hyphenated group names.
#'   Usually used in combination with `data`.
#'
#' @param alpha Numeric value between 0 and 1. The significance level (alpha) for determining
#'   which comparisons are significantly different. Comparisons with p-values below this
#'   threshold are considered significant. Default is 0.05.
#' @param gr1_col Character string. Name of the column in the data frame containing
#'   the first group names in each pairwise comparison. Default is `"group1"`.
#'   Only used for the data.frame method. The function will construct comparisons
#'   in the format `gr2-gr1`.
#' @param gr2_col Character string. Name of the column in the data frame containing
#'   the second group names in each pairwise comparison. Default is `"group2"`.
#'   Only used for the data.frame method.
#' @param p_val_col Character string. Name of the column in the data frame containing
#'   the p-values for each comparison. Default is `"p.adj"` (adjusted p-values).
#'   Only used for the data.frame method. Can also be `"p_value"` or any other
#'   column name containing numeric p-values.
#' @param remove_space Logical. If `TRUE`, removes spaces from comparison strings.
#'   Default is `FALSE` for the data.frame and DescTools methods. For DescTools,
#'   all four cleaning options act on group names. Cleaning DescTools group
#'   names errors if it makes distinct names identical or empty.
#' @param remove_equal Logical. Removes equal signs from comparison strings.
#'   Default is `FALSE` for DescTools methods and `TRUE` for comparison strings
#'   in other methods.
#' @param swap_colon Logical. Replaces colons with hyphens. Default is `FALSE`
#'   for DescTools methods and `TRUE` for comparison strings in other methods.
#' @param swap_vs Logical. Replaces "vs" with hyphens. Default is `FALSE`.
#' @param sep Character. Separator for comparison strings (default `"-"`).
#'   Used with single-variable formulas; it does not resolve ambiguity when
#'   group names themselves contain hyphens. DescTools methods require `"-"`.
#' @param group_names Optional character vector of unique, non-empty original
#'   group names for DescTools results. Used to resolve comparison labels; each
#'   label must identify exactly one pair. Required for a single unnamed p-value
#'   from `ConoverTest(out.list = FALSE)`, which does not retain its group names.
#'
#' @return A data frame of class `c("cld_object", "data.frame")` with three columns:
#' * `group` - Character. The names of the groups being compared
#' * `cld` - Character. The compact letter display for each group. Groups sharing
#'   at least one letter are not significantly different from each other
#' * `spaced_cld` - Character. A monospaced version of the CLD where spaces are
#'   replaced with underscores, useful for maintaining alignment in output
#'
#' The rows are ordered according to the group names. Groups with the same letter(s)
#' do not differ significantly at the specified alpha level.
#' When comparisons are incomplete, printing the result states their scope;
#' untested pairs must not be interpreted as nonsignificant.
#' Matrix inputs may contain one triangle or both. When both values for a pair
#' are present, they must agree; if only one is present, that value is used.
#'
#' @family compact letter display functions
#' @family main functions
#' @concept main_functions
#' @concept cld_creation
#' @keywords htest
#'
#' @seealso
#' **Helper Functions:**
#' * [pval_matrix_to_df()] for converting p-value matrices to data frames
#' * [as_cld()] for converting other formats to cld_object
#'
#' **Output Methods:**
#' * [print.cld_object()] for displaying CLD results
#' * [cld_methods] for coercion methods (as.data.frame, as.character, as_tibble)
#'
#' **Underlying Algorithm:**
#' * [multcompView::multcompLetters()] for the letter generation algorithm
#'
#' @references
#' Piepho HP (2004). An algorithm for a letter-based representation of
#' all-pairwise comparisons. Journal of Computational and Graphical Statistics,
#' 13(2), 456-466. \doi{10.1198/1061860043515}, available at
#' https://www.tandfonline.com/doi/abs/10.1198/1061860043515
#'
#' @section Handling Group Names with Hyphens:
#' The underlying multcompView package uses hyphens (`-`) as the default separator
#' between group names in comparison strings (e.g., "GroupA-GroupB"). This creates
#' a conflict when group names themselves contain hyphens (e.g., "Plant-based",
#' "Treatment-1").
#'
#' **Automatic Handling:**
#' Most methods (matrix, data.frame, pairwise.htest, pairwise_pval_df, and others)
#' automatically detect and handle hyphens in group names by:
#' 1. Assigning unique temporary identifiers to the groups
#' 2. Processing the comparisons using those identifiers
#' 3. Restoring the original names in the output
#'
#' This is silent by default. To show an informational message, use
#' `quiet_hyphen_warning = FALSE`.
#'
#' **Formula and DescTools Method Limitations:**
#' The formula method (e.g., `make_cld(p_value ~ comparison, data = df)`) has
#' limited support for group names with hyphens because it receives pre-formatted
#' comparison strings where the separator hyphens cannot be reliably distinguished
#' from hyphens within group names. DescTools methods can use a structured
#' p-value matrix, or `group_names` to identify a unique pair for each
#' comparison label. If neither is available, labels must contain exactly one
#' separating hyphen. Ambiguous or unmatched labels cause an error.
#' `ConoverTest(out.list = FALSE)` with two groups loses its names in DescTools;
#' supply exactly two original names via `group_names` in that case.
#'
#' **Best Practice for Hyphenated Group Names:**
#' Use the data.frame method with `gr1_col` and `gr2_col` parameters. This method
#' handles hyphens automatically and seamlessly. For example:
#' ```r
#' # Instead of: make_cld(p_value ~ comparison, data = df)
#' # Use: make_cld(df, gr1_col = "group1", gr2_col = "group2", p_val_col = "p_value")
#' ```
#'
#' **Alternative Workarounds for Formula Method:**
#' * Convert your data to matrix format (also handles hyphens automatically)
#' * Replace hyphens in group names with underscores before creating comparisons
#' * Use a different separator in comparison strings (e.g., " vs " with `swap_vs = TRUE`)
#'
#' @export
#'
#' @examples
#' # Example 1: Using pairwise.htest (Wilcoxon test)
#' obj1 <- stats::pairwise.wilcox.test(chickwts$weight, chickwts$feed, exact = FALSE)
#' cld::make_cld(obj1)
#'
#' # Example 2: Using pairwise.htest (t-test)
#' obj2 <- with(OrchardSprays, stats::pairwise.t.test(decrease, treatment))
#' cld::make_cld(obj2)
#'
#' # Example 3: Using pairwise.htest (proportion test)
#' \donttest{
#' smokers <- c(83, 90, 129, 70)
#' patients <- c(86, 93, 136, 82)
#' obj3 <- stats::pairwise.prop.test(smokers, patients)
#' cld::make_cld(obj3)
#' }
#'
#' # Example 4: Using PMCMR objects
#' \donttest{
#' obj4 <- PMCMRplus::kwAllPairsConoverTest(count ~ spray, data = InsectSprays)
#' cld::make_cld(obj4)
#' }
#'
#' # Example 5: Using DescTools objects
#' if (requireNamespace("DescTools", quietly = TRUE)) {
#'   obj5 <- DescTools::ConoverTest(
#'     weight ~ group, data = PlantGrowth, method = "holm"
#'   )
#'   cld::make_cld(obj5)
#'
#'   # The matrix output from out.list = FALSE is supported as well.
#'   obj5_matrix <- DescTools::ConoverTest(
#'     weight ~ group, data = PlantGrowth, method = "holm", out.list = FALSE
#'   )
#'   cld::make_cld(obj5_matrix)
#' }
#'
#' # Example 6: Using rstatix data frames (via data.frame method)
#' \donttest{
#' obj6 <- rstatix::games_howell_test(PlantGrowth, weight ~ group)
#' cld::make_cld(obj6, gr1_col = "group1", gr2_col = "group2", p_val_col = "p.adj")
#' }
#'
#' # Example 7: Using formula interface
#' my_dataframe <- utils::read.table(
#'   text = c(
#'     'Comparison     p_value p_adjust
#'     "EE - GB = 0"        1 1.000000
#'     "EE - CY = 0" 0.001093 0.003279
#'     "GB - CY = 0" 0.005477 0.008216'
#'   ),
#'   header = TRUE
#' )
#' cld::make_cld(p_adjust ~ Comparison, data = my_dataframe)
#'
#' # Example 8: Using a symmetric matrix of p-values
#' # Create matrix
#' m <- c(
#'   1.00, 0.22, 0.05, 0.00,
#'   0.22, 1.00, 0.17, 0.01,
#'   0.05, 0.17, 1.00, 0.22,
#'   0.00, 0.01, 0.22, 1.00
#' )
#' obj8 <- matrix(m, nrow = 4)
#' rownames(obj8) <- colnames(obj8) <- c("P", "O", "I", "U")
#' obj8
#'
#' # Make CLD
#' cld::make_cld(obj8)
#'
#' # Example 9: Using data.frame method with custom column names
#' my_data <- data.frame(
#'   group1 = c("A", "A", "B"),
#'   group2 = c("B", "C", "C"),
#'   p.adj = c(0.001, 0.045, 0.892)
#' )
#' cld::make_cld(my_data, gr1_col = "group1", gr2_col = "group2", p_val_col = "p.adj")
#'
#' # Separate group columns safely support hyphens in group names
#' hyphenated <- data.frame(
#'   group1 = c("Plant-based", "Plant-based", "Control"),
#'   group2 = c("Control", "Synthetic-A", "Synthetic-A"),
#'   p.adj = c(0.01, 0.05, 0.8)
#' )
#' cld::make_cld(p.adj ~ group1 + group2, data = hyphenated)
#'
#' # State explicitly when only one control group was compared with all others
#' control_comparisons <- data.frame(
#'   group1 = c("Control", "Control"),
#'   group2 = c("Low", "High"),
#'   p.adj = c(0.01, 0.2)
#' )
#' cld::make_cld(
#'   control_comparisons,
#'   incomplete = "one_vs_all",
#'   control_group = "Control"
#' )
#'
#' # Handling a missing p-value as nonsignificant is an explicit assumption
#' comparisons_with_na <- data.frame(
#'   group1 = c("A", "A", "B"),
#'   group2 = c("B", "C", "C"),
#'   p.adj = c(0.01, NA_real_, 0.8)
#' )
#' cld::make_cld(comparisons_with_na, na_action = "not_significant")
#'
make_cld <- function(obj, ..., alpha = 0.05) {
  checkmate::assert_number(alpha, lower = 0, upper = 1)
  UseMethod("make_cld", obj)
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname make_cld
#' @export
make_cld.pairwise.htest <- function(obj, ..., alpha = 0.05) {
  checkmate::assert_number(alpha, lower = 0, upper = 1)

  m1 <- obj$p.value
  df <- pval_matrix_to_df(m1, na.rm = FALSE)
  group_order <- unique(c(
    if (is.null(colnames(m1))) as.character(seq_len(ncol(m1))) else colnames(m1),
    if (is.null(rownames(m1))) as.character(seq_len(nrow(m1))) else rownames(m1)
  ))
  df <- df[match(df$gr2, group_order) > match(df$gr1, group_order),
           , drop = FALSE]
  res <- make_cld_df(
    gr1          = df$gr1,
    gr2          = df$gr2,
    p_value      = df$p_values,
    threshold    = alpha,
    remove_space = TRUE,
    ...
  )
  attr(res, "method") <- obj$method
  res
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname make_cld
#' @export
make_cld.PMCMR <- function(obj, ..., alpha = 0.05) {
  make_cld.pairwise.htest(obj, ..., alpha = alpha)
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname make_cld
#' @export
make_cld.PostHocTest <- function(
  obj, ..., alpha = 0.05,
  remove_space = FALSE, remove_equal = FALSE, swap_colon = FALSE,
  swap_vs = FALSE, sep = "-", group_names = NULL
) {
  checkmate::assert_number(alpha, lower = 0, upper = 1)
  checkmate::assert_flag(remove_space)
  checkmate::assert_flag(remove_equal)
  checkmate::assert_flag(swap_colon)
  checkmate::assert_flag(swap_vs)
  checkmate::assert_string(sep)
  checkmate::assert_character(group_names, min.len = 2, min.chars = 1,
                              any.missing = FALSE, unique = TRUE, null.ok = TRUE)

  if (sep != "-") {
    stop("DescTools comparison labels use '-'; a custom sep is not supported.",
         call. = FALSE)
  }

  matrix_output <- identical(attr(obj, "out.list"), FALSE)
  comparisons <- if (!matrix_output) rownames(obj[[1]]) else NULL
  use_pmat <- inherits(obj, "DunnTest") && !inherits(obj, "ConoverTest") &&
    is.matrix(obj$pmat) && (matrix_output && !is.matrix(obj[[1]]) ||
      !matrix_output && is.null(group_names) && !is.null(comparisons) &&
      !anyNA(comparisons) &&
      any(vapply(gregexpr("-", comparisons, fixed = TRUE),
                 function(x) sum(x > 0) > 1, logical(1))))

  if (use_pmat || matrix_output && is.matrix(obj[[1]])) {
    p_matrix <- if (use_pmat) obj$pmat else obj[[1]]
    checkmate::assert_matrix(p_matrix, mode = "numeric")
    rn <- rownames(p_matrix)
    cn <- colnames(p_matrix)
    if (is.null(rn) || is.null(cn) || anyNA(rn) || anyNA(cn) ||
        any(!nzchar(rn)) || any(!nzchar(cn)) ||
        anyDuplicated(rn) || anyDuplicated(cn)) {
      stop("DescTools p-value matrices must have unique, non-empty row and column names.",
           call. = FALSE)
    }
    if (use_pmat) {
      if (nrow(p_matrix) != ncol(p_matrix) || !identical(rn, cn)) {
        stop("DescTools pmat must have matching row and column names.", call. = FALSE)
      }
      p_matrix[upper.tri(p_matrix, diag = TRUE)] <- NA_real_
    }
    if (use_pmat) {
      indices <- which(lower.tri(p_matrix))
      df <- data.frame(
        gr1 = colnames(p_matrix)[col(p_matrix)[indices]],
        gr2 = rownames(p_matrix)[row(p_matrix)[indices]],
        p_values = p_matrix[indices],
        stringsAsFactors = FALSE
      )
    } else {
      df <- pval_matrix_to_df(p_matrix, na.rm = FALSE)
      group_order <- unique(c(colnames(p_matrix), rownames(p_matrix)))
      df <- df[match(df$gr2, group_order) > match(df$gr1, group_order),
               , drop = FALSE]
    }
    if (nrow(df) == 0L || any(df$gr1 == df$gr2)) {
      stop("DescTools p-value matrix must contain comparisons between distinct groups.",
           call. = FALSE)
    }
    if (use_pmat && !matrix_output &&
        (!identical(comparisons, paste0(df$gr2, "-", df$gr1)) ||
         !isTRUE(all.equal(unname(obj[[1]][, "pval"]), df$p_values)))) {
      stop("DescTools comparison labels or p-values are inconsistent with pmat.",
           call. = FALSE)
    }
    pairs <- Map(c, df$gr2, df$gr1)
    p_values <- df$p_values
  } else if (matrix_output) {
    if (!is.numeric(obj[[1]]) || length(obj[[1]]) != 1L ||
        is.na(obj[[1]]) || length(group_names) != 2L) {
      stop(
        "A single DescTools p-value has no group labels; supply exactly two ",
        "original names using group_names.",
        call. = FALSE
      )
    }
    pairs <- list(group_names)
    p_values <- obj[[1]]
  } else {
    p_values <- obj[[1]][, "pval"]
    if (is.null(comparisons) || anyNA(comparisons)) {
      stop("DescTools comparison labels are missing.", call. = FALSE)
    }
    if (is.null(group_names)) {
      if (any(!grepl("^[^-]+-[^-]+$", comparisons))) {
        stop(
          "DescTools comparison labels must contain exactly one '-' between ",
          "non-empty group names; ambiguous labels cannot be parsed. ",
          "Supply the original names using group_names.",
          call. = FALSE
        )
      }
      pairs <- strsplit(comparisons, "-", fixed = TRUE)
    } else {
      pairs <- lapply(comparisons, function(label) {
        positions <- gregexpr("-", label, fixed = TRUE)[[1]]
        positions <- positions[positions > 0]
        left <- substr(rep(label, length(positions)), 1L, positions - 1L)
        right <- substring(rep(label, length(positions)), positions + 1L)
        valid <- left %in% group_names & right %in% group_names & left != right
        if (sum(valid) != 1L) {
          stop("DescTools comparison '", label,
               "' does not match exactly one pair of group_names.",
               call. = FALSE)
        }
        c(left[valid], right[valid])
      })
    }
  }

  groups <- unique(unlist(pairs, use.names = FALSE))
  if (!is.null(group_names) && any(!groups %in% group_names)) {
    stop("group_names must include every group in the DescTools result.",
         call. = FALSE)
  }
  cleaned <- groups
  if (remove_space) cleaned <- gsub(" ", "", cleaned, fixed = TRUE)
  if (remove_equal) cleaned <- gsub("=", "", cleaned, fixed = TRUE)
  if (swap_colon) cleaned <- gsub(":", "-", cleaned, fixed = TRUE)
  if (swap_vs) cleaned <- gsub("vs", "-", cleaned, fixed = TRUE)

  if (any(!nzchar(cleaned)) || anyDuplicated(cleaned)) {
    stop(
      "Cleaning group names would create empty names or make distinct groups ",
      "the same; change the cleaning options.",
      call. = FALSE
    )
  }
  group_map <- stats::setNames(cleaned, groups)

  res <- make_cld_df(
    gr1       = unname(group_map[vapply(pairs, `[`, character(1), 1)]),
    gr2       = unname(group_map[vapply(pairs, `[`, character(1), 2)]),
    p_value   = p_values,
    threshold = alpha,
    ...
  )
  attr(res, "method") <- class(obj)[1]
  res
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname make_cld
#' @export
make_cld.DunnTest <- function(obj, ..., alpha = 0.05) {
  # DunnTest from DescTools has the same structure as PostHocTest
  make_cld.PostHocTest(obj, ..., alpha = alpha)
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname make_cld
#' @export
make_cld.formula <- function(obj, ..., data = NULL, alpha = 0.05) {
  checkmate::assert_number(alpha, lower = 0, upper = 1)

  data <- extract_data(obj, data, na.action = stats::na.pass)
  
  # Check if formula uses two group variables (p_value ~ gr1 + gr2)
  # or comparison strings (p_value ~ comparison)
  rhs_vars <- all.vars(obj[[3]])  # Right-hand side variables
  
  if (length(rhs_vars) == 2) {
    # Two-variable formula: p_value ~ gr1 + gr2
    # This approach handles hyphens automatically!
    lhs_var <- all.vars(obj[[2]])[1]  # p-value column
    
    # Extract ... arguments
    dots <- list(...)
    
    # Use threshold from ... if present, otherwise use alpha
    if (!"threshold" %in% names(dots)) {
      dots$threshold <- alpha
    }
    
    # Call make_cld_df with gr1/gr2 approach
    res <- do.call(
      make_cld_df,
      c(
        list(
          gr1     = data[[rhs_vars[1]]],
          gr2     = data[[rhs_vars[2]]],
          p_value = data[[lhs_var]]
        ),
        dots
      )
    )
  } else {
    # Single-variable formula: p_value ~ comparison
    # Traditional approach with comparison strings
    res <- make_cld_df(
      obj,
      data      = data,
      threshold = alpha,
      ...
    )
  }
  
  attr(res, "method") <- "formula"
  res
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname make_cld
#' @export
make_cld.matrix <- function(obj, ..., alpha = 0.05) {
  checkmate::assert_number(alpha, lower = 0, upper = 1)
  checkmate::assert_matrix(obj, mode = "numeric")

  df <- square_pval_matrix_to_df(obj)
  res <- make_cld.pairwise_pval_df(df, ..., alpha = alpha)
  attr(res, "method") <- "matrix"
  res
}
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname make_cld
#' @export
make_cld.data.frame <- function(
  obj, ..., alpha = 0.05,
  gr1_col = "group1", gr2_col = "group2", p_val_col = "p.adj",
  remove_space = FALSE
) {
  checkmate::assert_number(alpha, lower = 0, upper = 1)
  checkmate::assert_string(gr1_col)
  checkmate::assert_string(gr2_col)
  checkmate::assert_string(p_val_col)

  # Check that required columns exist
  if (!gr1_col %in% names(obj)) {
    stop(
      "Column '", gr1_col, "' not found in data frame.\n",
      "Available columns: ", paste(names(obj), collapse = ", "),
      call. = FALSE
    )
  }
  if (!gr2_col %in% names(obj)) {
    stop(
      "Column '", gr2_col, "' not found in data frame.\n",
      "Available columns: ", paste(names(obj), collapse = ", "),
      call. = FALSE
    )
  }
  if (!p_val_col %in% names(obj)) {
    stop(
      "Column '", p_val_col, "' not found in data frame.\n",
      "Available columns: ", paste(names(obj), collapse = ", "),
      call. = FALSE
    )
  }

  res <- make_cld_df(
    gr1          = obj[[gr2_col]],
    gr2          = obj[[gr1_col]],
    p_value      = obj[[p_val_col]],
    threshold    = alpha,
    remove_space = remove_space,
    ...
  )
  attr(res, "method") <- "data.frame"
  res
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname make_cld
#' @export
make_cld.pairwise_pval_df <- function(obj, ..., alpha = 0.05) {
  checkmate::assert_number(alpha, lower = 0, upper = 1)

  res <- make_cld_df(
    gr1       = obj$gr1,
    gr2       = obj$gr2,
    p_value   = obj$p_values,
    threshold = alpha,
    ...
  )
  attr(res, "method") <- "pairwise_pval_df"
  res
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
