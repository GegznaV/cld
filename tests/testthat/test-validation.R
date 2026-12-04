# Tests for parameter validation ============================================

test_that("alpha parameter validation works", {
  obj1 <- pairwise.wilcox.test(
    chickwts$weight,
    chickwts$feed,
    exact = FALSE
  )

  expect_error(make_cld(obj1, alpha = -0.1), "Element 1 is not >= 0")
  expect_error(make_cld(obj1, alpha = 1.5), "Element 1 is not <= 1")
  expect_error(make_cld(obj1, alpha = "0.05"), "Must be of type 'number'")
})

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("alpha parameter must be numeric", {
  df <- data.frame(
    group1 = c("A", "A", "B"),
    group2 = c("B", "C", "C"),
    p.adj = c(0.9, 0.02, 0.03)
  )

  expect_error(make_cld(df, alpha = "0.05"), "Must be of type 'number'")
  expect_error(make_cld(df, alpha = NULL), "Must be of type 'number'")
})

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("alpha parameter works with valid values", {
  obj1 <- pairwise.wilcox.test(
    chickwts$weight,
    chickwts$feed,
    exact = FALSE
  )

  # Should work with valid alpha values
  expect_s3_class(make_cld(obj1, alpha = 0.01), "cld_object")
  expect_s3_class(make_cld(obj1, alpha = 0.05), "cld_object")
  expect_s3_class(make_cld(obj1, alpha = 0.10), "cld_object")
  expect_s3_class(make_cld(obj1, alpha = 0.50), "cld_object")
  expect_s3_class(make_cld(obj1, alpha = 1.00), "cld_object")
  expect_s3_class(make_cld(obj1, alpha = 0.00), "cld_object")
})

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Tests for make_cld.data.frame column validation ---------------------------

test_that("make_cld.data.frame errors when gr1_col is missing", {
  df <- data.frame(
    group2 = c("A", "B"),
    p.adj = c(0.01, 0.05)
  )
  
  expect_error(
    make_cld(df, gr1_col = "group1", gr2_col = "group2", p_val_col = "p.adj"),
    "Column 'group1' not found"
  )
})

test_that("make_cld.data.frame errors when gr2_col is missing", {
  df <- data.frame(
    group1 = c("A", "B"),
    p.adj = c(0.01, 0.05)
  )
  
  expect_error(
    make_cld(df, gr1_col = "group1", gr2_col = "group2", p_val_col = "p.adj"),
    "Column 'group2' not found"
  )
})

test_that("make_cld.data.frame errors when p_val_col is missing", {
  df <- data.frame(
    group1 = c("A", "B"),
    group2 = c("B", "C")
  )
  
  expect_error(
    make_cld(df, gr1_col = "group1", gr2_col = "group2", p_val_col = "p.adj"),
    "Column 'p.adj' not found"
  )
})

test_that("p-values must be numeric, finite, and within their valid range", {
  valid <- data.frame(
    group1 = c("A", "A", "B"),
    group2 = c("B", "C", "C"),
    p.adj = c(0, 0.05, 1)
  )

  expect_s3_class(make_cld(valid), "cld_object")
  expect_equal(
    attr(make_cld(valid), "n_significant"),
    1
  )

  invalid_values <- list(
    c("1e-4", "0.5", "0.8"),
    c(0.5 + 0i, 0.5 + 0i, 0.8 + 0i),
    c(-0.1, 0.5, 0.8),
    c(0.5, 1.1, 0.8),
    c(0.5, Inf, 0.8),
    c(0.5, NaN, 0.8)
  )
  for (p_values in invalid_values) {
    invalid <- valid
    invalid$p.adj <- p_values
    expect_error(make_cld(invalid), "numeric vector|finite numbers|between 0 and 1")
  }

  adjusted <- stats::p.adjust(0.8, method = "bonferroni", n = 5)
  expect_identical(adjusted, 1)
  expect_equal(
    attr(make_cld(transform(valid[1, , drop = FALSE], p.adj = adjusted),
                  gr1_col = "group1", gr2_col = "group2",
                  p_val_col = "p.adj"), "n_significant"),
    0
  )
})

test_that("na_action explicitly controls missing p-values", {
  df <- data.frame(
    group1 = c("A", "A", "B"),
    group2 = c("B", "C", "C"),
    p.adj = c(NA_real_, 0.01, 0.01)
  )

  expect_error(make_cld(df), "p-values contain NA")
  expect_warning(
    omitted <- make_cld(df, na_action = "omit", incomplete = "partial"),
    "1 comparison was omitted"
  )
  expect_equal(attr(omitted, "n_comparisons"), 2)

  treated <- make_cld(df, na_action = "not_significant")
  letters <- setNames(treated$cld, treated$group)
  expect_gt(length(intersect(strsplit(letters[["A"]], "")[[1]],
                             strsplit(letters[["B"]], "")[[1]])), 0)
  expect_equal(attr(treated, "n_comparisons"), 3)

  expect_silent(
    formula_result <- make_cld(
      p.adj ~ group1 + group2, data = df,
      na_action = "not_significant"
    )
  )
  expect_equal(attr(formula_result, "n_comparisons"), 3)
  expect_error(
    make_cld(p.adj ~ group1 + group2, data = df),
    "p-values contain NA"
  )

  only_missing <- df[1, , drop = FALSE]
  expect_error(
    expect_warning(make_cld(only_missing, na_action = "omit")),
    "No comparisons with non-missing p-values remain"
  )
})

test_that("matrix p-value paths preserve missing tested comparisons", {
  matrix_p <- matrix(
    c(1, NA_real_, 0.01,
      NA_real_, 1, 0.02,
      0.01, 0.02, 1),
    nrow = 3,
    dimnames = list(LETTERS[1:3], LETTERS[1:3])
  )

  expect_error(make_cld(matrix_p), "p-values contain NA")
  expect_warning(
    result <- make_cld(matrix_p, na_action = "omit", incomplete = "partial"),
    "1 comparison was omitted"
  )
  expect_equal(attr(result, "n_comparisons"), 2)

  pairwise <- pairwise.wilcox.test(
    chickwts$weight, chickwts$feed, exact = FALSE
  )
  pairwise$p.value["linseed", "casein"] <- NA_real_
  expect_error(make_cld(pairwise), "p-values contain NA")
  expect_warning(
    make_cld(pairwise, na_action = "omit", incomplete = "partial"),
    "1 comparison was omitted"
  )
})

test_that("incomplete pairwise results warn, error, or require explicit scope", {
  one_vs_all <- data.frame(
    group1 = c("Control", "Control"),
    group2 = c("Low", "High"),
    p.adj = c(0.01, 0.02)
  )

  expect_warning(
    warned <- make_cld(one_vs_all),
    "Control.*compared with all remaining groups"
  )
  expect_identical(attr(warned, "comparison_scope"), "one_vs_all")
  expect_identical(attr(warned, "control_group"), "Control")

  expect_error(
    make_cld(one_vs_all, incomplete = "error"),
    "Only 2 of 3"
  )
  expect_silent(
    explicit <- make_cld(
      one_vs_all, incomplete = "one_vs_all", control_group = "Control"
    )
  )
  expect_identical(attr(explicit, "comparison_scope"), "one_vs_all")
  expect_error(
    make_cld(one_vs_all, incomplete = "one_vs_all", control_group = "Low"),
    "exactly one comparison"
  )

  partial <- data.frame(
    group1 = c("A", "B", "C"),
    group2 = c("B", "C", "D"),
    p.adj = c(0.01, 0.02, 0.03)
  )
  expect_silent(explicit_partial <- make_cld(partial, incomplete = "partial"))
  expect_identical(attr(explicit_partial, "comparison_scope"), "partial")
  expect_equal(attr(explicit_partial, "n_tested_pairs"), 3)
  expect_equal(attr(explicit_partial, "n_possible_pairs"), 6)
})

test_that("duplicate pairs collapse only when their p-values agree", {
  duplicated <- data.frame(
    group1 = c("A", "B", "A", "B"),
    group2 = c("B", "A", "C", "C"),
    p.adj = c(0.8, 0.8, 0.01, 0.01)
  )

  result <- make_cld(duplicated)
  expect_equal(attr(result, "n_comparisons"), 3)
  expect_equal(attr(result, "n_significant"), 2)

  conflicting <- duplicated
  conflicting$p.adj[2] <- 0.02
  expect_error(make_cld(conflicting), "Conflicting p-values")

  hyphenated <- data.frame(
    group1 = c("Plant-based", "Control"),
    group2 = c("Control", "Plant-based"),
    p.adj = c(0.8, 0.8)
  )
  expect_silent(hyphenated_result <- make_cld(hyphenated))
  expect_equal(attr(hyphenated_result, "n_comparisons"), 1)
  expect_setequal(hyphenated_result$group, c("Plant-based", "Control"))
})
