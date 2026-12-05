#' Convert objects to cld_object
#'
#' Generic function to convert various objects to `cld_object` format.
#' This is useful when you have CLD results from other packages or
#' custom formats and want to use them with cld's methods.
#'
#' @param x Object to convert to `cld_object`
#' @param ... Additional arguments passed to methods
#'
#' @return A `cld_object` (data frame with class `c("cld_object", "data.frame")`)
#'   containing three columns:
#' * `group` - Character. The names of the groups
#' * `cld` - Character. The compact letter display for each group
#' * `spaced_cld` - Character. A monospaced version of the CLD where spaces are
#'   replaced with underscores. In `cld`, each character represents one letter;
#'   shared letters are aligned to the same position. An existing `spaced_cld`
#'   column is preserved as supplied. Missing `cld` values remain missing, and
#'   empty input produces an empty `spaced_cld` column.
#'
#' @details
#' The `as_cld()` function provides a way to convert various formats to
#' the standard `cld_object` structure. This is particularly useful when:
#' * Working with CLD results from other packages
#' * Converting custom formats to use cld's print and coercion methods
#' * Creating CLD objects programmatically
#'
#' @family helper functions
#' @family data conversion functions
#' @concept helper_functions
#' @concept data_conversion
#' @keywords manip
#'
#' @seealso
#' * [make_cld()] for creating compact letter displays
#' * [pval_matrix_to_df()] for converting p-value matrices
#' * [cld_methods] for other cld_object methods
#'
#' @export
#'
#' @examples
#' # Convert from data frame
#' df <- data.frame(
#'   group = c("A", "B", "C"),
#'   cld = c("a", "ab", "b")
#' )
#' as_cld(df)
#'
#' # Convert from named character vector
#' letters_vec <- c(A = "a", B = "ab", C = "b")
#' as_cld(letters_vec)
#'
#' # Shared letters are aligned in spaced_cld; missing CLDs remain missing
#' as_cld(data.frame(
#'   group = c("A", "B", "C", "D"),
#'   cld = c("a", "ab", "b", NA_character_)
#' ))
as_cld <- function(x, ...) {
  UseMethod("as_cld")
}

#' @rdname as_cld
#' @export
as_cld.data.frame <- function(x, ...) {
  # Validate required columns
  if (!"group" %in% names(x)) {
    stop("Data frame must have a 'group' column.", call. = FALSE)
  }
  if (!"cld" %in% names(x)) {
    stop("Data frame must have a 'cld' column.", call. = FALSE)
  }

  # Create spaced_cld if not present
  if (!"spaced_cld" %in% names(x)) {
    cld_values <- as.character(x$cld)
    letter_sets <- lapply(cld_values, function(letters) {
      if (is.na(letters)) character(0) else strsplit(letters, "", fixed = TRUE)[[1]]
    })
    letter_order <- unique(unlist(letter_sets, use.names = FALSE))
    spaced <- vapply(seq_along(cld_values), function(i) {
      if (is.na(cld_values[i])) {
        NA_character_
      } else {
        paste0(ifelse(letter_order %in% letter_sets[[i]], letter_order, " "),
               collapse = "")
      }
    }, character(1))
    x$spaced_cld <- gsub(" ", "_", spaced, fixed = TRUE)
  }

  # Ensure correct column order
  x <- x[, c("group", "cld", "spaced_cld")]

  # Add class if not already present
  if (!"cld_object" %in% class(x)) {
    class(x) <- c("cld_object", class(x))
  }

  x
}

#' @rdname as_cld
#' @export
as_cld.character <- function(x, ...) {
  # Assume x is a named character vector where names are groups
  if (is.null(names(x))) {
    stop("Character vector must be named (names = groups, values = letters).",
      call. = FALSE)
  }

  df <- data.frame(
    group = names(x),
    cld = as.character(x)
  )

  as_cld.data.frame(df)
}

#' @rdname as_cld
#' @export
as_cld.cld_object <- function(x, ...) {
  # Already a cld_object, just return it
  x
}
