#' Convert matrix with p-values to data frame
#'
#' This function converts a matrix of p-values into a data frame with three columns:
#' `gr1` (column names), `gr2` (row names), and `p_values` (the p-values).
#' This is particularly useful when you have a symmetric matrix of p-values from
#' pairwise comparisons and need to convert it to a long-format data frame for
#' further analysis or for use with [make_cld()].
#'
#' @param x A numeric matrix containing p-values. If the matrix has no column or row names,
#'   they will be assigned sequential numbers. The matrix can be symmetric (with diagonal
#'   and upper/lower triangle) or triangular.
#' @param na.rm Logical. If `TRUE` (default), remove rows with missing values.
#'   Set to `FALSE` to retain missing p-values for a downstream `make_cld()`
#'   call with an explicit `na_action`.
#'
#' @return A data frame of class `c("pairwise_pval_df", "data.frame")` with columns:
#' * `gr1` - names from the columns of the matrix
#' * `gr2` - names from the rows of the matrix
#' * `p_values` - the corresponding p-values; missing values are excluded by default
#'   or retained when `na.rm = FALSE`
#'
#' @family helper functions
#' @family data conversion functions
#' @concept helper_functions
#' @concept data_conversion
#' @keywords manip
#'
#' @seealso
#' * [make_cld()] for creating compact letter displays from the resulting data frame
#' * [as_cld()] for converting other formats to cld_object
#'
#' @export
#'
#' @examples
#' # Create a triangular matrix of pairwise p-values
#' m <- matrix(
#'   NA_real_,
#'   nrow = 3,
#'   ncol = 3,
#'   dimnames = list(c("A", "B", "C"), c("A", "B", "C"))
#' )
#' m[2, 1] <- 0.05
#' m[3, 1] <- 0.01
#' m[3, 2] <- 0.03
#'
#' # Convert to pairwise data and create a display
#' pairs <- cld::pval_matrix_to_df(m)
#' pairs
#' cld::make_cld(pairs)
#'
#' # Keep an NA comparison for an explicit downstream NA policy
#' cross_p <- matrix(
#'   c(0.01, 0.05, NA_real_, 0.8),
#'   nrow = 2,
#'   dimnames = list(c("Control", "Low"), c("High", "Reference"))
#' )
#' pairs <- cld::pval_matrix_to_df(cross_p, na.rm = FALSE)
#' cld::make_cld(
#'   pairs, na_action = "not_significant", incomplete = "partial"
#' )
#' @importFrom stats complete.cases
pval_matrix_to_df <- function(x, na.rm = TRUE) {
  checkmate::assert_flag(na.rm)

  if (is.null(colnames(x))) colnames(x) <- seq_len(ncol(x))
  if (is.null(rownames(x))) rownames(x) <- seq_len(nrow(x))

  df <- data.frame(
    gr1 = colnames(x)[col(x)],
    gr2 = rownames(x)[row(x)],
    p_values = c(x)
  )

  if (na.rm) {
    df <- df[stats::complete.cases(df), ]
  }

  structure(df, class = c("pairwise_pval_df", "data.frame"))
}
