# Tests for DescTools package integration ===================================

test_that("`make_cld.PostHocTest` works with ConoverTest", {
  skip_if_not_installed("DescTools")

  data(PlantGrowth, package = "datasets")
  obj1 <- DescTools::ConoverTest(weight ~ group, data = PlantGrowth)

  result <- make_cld(obj1)

  expect_s3_class(result, "cld_object")
  expect_equal(nrow(result), 3)
  # Check that all expected groups are present (order may vary)
  expect_setequal(as.character(result$group), c("ctrl", "trt1", "trt2"))
  expect_true(all(c("group", "cld", "spaced_cld") %in% names(result)))
})

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("`make_cld.PostHocTest` works with DunnettTest", {
  skip_if_not_installed("DescTools")

  data(PlantGrowth, package = "datasets")
  obj2 <- DescTools::DunnettTest(weight ~ group, data = PlantGrowth)

  expect_warning(
    result <- make_cld(obj2),
    "ctrl.*compared with all remaining groups"
  )

  expect_s3_class(result, "cld_object")
  expect_equal(nrow(result), 3)
  expect_true(all(c("group", "cld", "spaced_cld") %in% names(result)))
})

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("`make_cld.DunnTest` works with DunnTest", {
  skip_if_not_installed("DescTools")

  data(PlantGrowth, package = "datasets")
  obj3 <- DescTools::DunnTest(weight ~ group, data = PlantGrowth)

  result <- make_cld(obj3)

  expect_s3_class(result, "cld_object")
  expect_equal(nrow(result), 3)
  # Check that all expected groups are present (order may vary)
  expect_setequal(as.character(result$group), c("ctrl", "trt1", "trt2"))
  expect_true(all(c("group", "cld", "spaced_cld") %in% names(result)))
})

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("`make_cld.PostHocTest` respects alpha parameter", {
  skip_if_not_installed("DescTools")

  data(PlantGrowth, package = "datasets")
  obj <- DescTools::ConoverTest(weight ~ group, data = PlantGrowth)

  result_005 <- make_cld(obj, alpha = 0.05)
  result_001 <- make_cld(obj, alpha = 0.01)

  expect_s3_class(result_005, "cld_object")
  expect_s3_class(result_001, "cld_object")

  # With stricter alpha, we might get different groupings
  # (not necessarily, depends on p-values)
  expect_equal(nrow(result_005), nrow(result_001))
})

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("`make_cld.PostHocTest` works with ScheffeTest", {
  skip_if_not_installed("DescTools")

  data(PlantGrowth, package = "datasets")
  obj <- DescTools::ScheffeTest(aov(weight ~ group, data = PlantGrowth))

  result <- make_cld(obj)

  expect_s3_class(result, "cld_object")
  expect_equal(nrow(result), 3)
  expect_true(all(c("group", "cld", "spaced_cld") %in% names(result)))
})

desctools_test_data <- function(labels) {
  data <- datasets::PlantGrowth
  data$group <- factor(data$group, levels = c("ctrl", "trt1", "trt2"),
                       labels = labels)
  data
}

expect_desctools_pairs <- function(result, p_values, alpha = 0.05) {
  pairs <- strsplit(names(p_values), "-", fixed = TRUE)
  letters <- setNames(result$cld, result$group)
  for (i in seq_along(p_values)) {
    left <- strsplit(letters[[pairs[[i]][1]]], "", fixed = TRUE)[[1]]
    right <- strsplit(letters[[pairs[[i]][2]]], "", fixed = TRUE)[[1]]
    expect_identical(length(intersect(left, right)) > 0, p_values[[i]] >= alpha)
  }
}

test_that("DescTools results work with two groups and one comparison", {
  skip_if_not_installed("DescTools")
  data <- subset(datasets::PlantGrowth, group != "trt2")
  data$group <- factor(as.character(data$group), levels = c("ctrl", "trt1"),
                       labels = c("Control A", "Treatment B"))
  results <- list(
    DescTools::ConoverTest(weight ~ group, data = data),
    DescTools::DunnTest(weight ~ group, data = data),
    DescTools::DunnettTest(weight ~ group, data = data),
    DescTools::ScheffeTest(stats::aov(weight ~ group, data = data))
  )

  for (obj in results) {
    p_values <- setNames(obj[[1]][, "pval"], rownames(obj[[1]]))
    for (alpha in c(0, 1)) {
      result <- make_cld(obj, alpha = alpha)
      expect_setequal(result$group, levels(data$group))
      expect_desctools_pairs(result, p_values, alpha)
      expect_equal(attr(result, "alpha"), alpha)
      expect_equal(attr(result, "n_comparisons"), 1)
      expect_equal(attr(result, "n_significant"), sum(p_values < alpha))
      expect_identical(attr(result, "method"), class(obj)[1])
    }

    rownames(obj[[1]]) <- "Treatment-B-Control"
    expect_error(make_cld(obj), "ambiguous|exactly one|inconsistent")
  }
})

test_that("DescTools results preserve spaces and comparison relationships", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("K", "T I", "T II"))
  results <- list(
    DescTools::ConoverTest(weight ~ group, data = data, method = "holm"),
    DescTools::DunnTest(weight ~ group, data = data),
    DescTools::DunnettTest(weight ~ group, data = data),
    DescTools::ScheffeTest(stats::aov(weight ~ group, data = data))
  )

  for (obj in results) {
    p_values <- obj[[1]][, "pval"]
    result <- make_cld(obj, alpha = 0.05, remove_space = FALSE,
                       incomplete = "partial")
    expect_setequal(result$group, levels(data$group))
    expect_desctools_pairs(result, p_values)
    expect_equal(attr(result, "alpha"), 0.05)
    expect_equal(attr(result, "n_comparisons"), length(p_values))
    expect_equal(attr(result, "n_significant"), sum(p_values < 0.05))
    expect_identical(attr(result, "method"), class(obj)[1])
  }
})

test_that("DescTools does not merge groups differing only by spaces", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("A B", "AB", "C"))
  obj <- DescTools::ConoverTest(weight ~ group, data = data)
  result <- make_cld(obj)

  expect_setequal(result$group, levels(data$group))
  expect_desctools_pairs(result, obj[[1]][, "pval"])
  expect_error(make_cld(obj, remove_space = TRUE), "same|colli")
})

test_that("DescTools preserves special characters and whitespace exactly", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c(" A  B ", "X:Y", " Z=Q "))
  obj <- DescTools::ConoverTest(weight ~ group, data = data)
  result <- make_cld(obj)

  expect_setequal(result$group, levels(data$group))
  expect_desctools_pairs(result, obj[[1]][, "pval"])
})

test_that("DescTools cleaning options are explicit and reject collisions", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("A B", "X:Y", "Z=Q"))
  obj <- DescTools::ConoverTest(weight ~ group, data = data)
  result <- make_cld(obj, remove_space = TRUE, remove_equal = TRUE,
                     swap_colon = TRUE, quiet_hyphen_warning = TRUE)
  expect_setequal(result$group, c("AB", "X-Y", "ZQ"))

  for (case in list(
    list(labels = c("A=B", "AB", "C"), args = list(remove_equal = TRUE)),
    list(labels = c("A:B", "AvsB", "C"), args = list(swap_colon = TRUE, swap_vs = TRUE)),
    list(labels = c(" ", "AB", "C"), args = list(remove_space = TRUE))
  )) {
    data <- desctools_test_data(case$labels)
    obj <- DescTools::ConoverTest(weight ~ group, data = data)
    expect_error(do.call(make_cld, c(list(obj), case$args)), "same|colli")
  }
})

test_that("DescTools rejects ambiguous or malformed comparison labels", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("A-B", "C", "D"))
  obj <- DescTools::ConoverTest(weight ~ group, data = data)
  expect_error(make_cld(obj), "ambiguous|exactly one")

  data <- desctools_test_data(c("A", "B", "C"))
  obj <- DescTools::ConoverTest(weight ~ group, data = data)
  for (label in c("AB", "A--B", "-B", "A-")) {
    invalid <- obj
    rownames(invalid[[1]])[1] <- label
    expect_error(make_cld(invalid), "ambiguous|exactly one")
  }
})

test_that("DescTools forwards display options and alpha", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("K", "T I", "T II"))
  obj <- DescTools::ConoverTest(weight ~ group, data = data)
  p_values <- obj[[1]][, "pval"]
  result <- make_cld(obj, alpha = 0.2, reversed = TRUE,
                     swap_compared_names = TRUE)
  expect_desctools_pairs(result, p_values, alpha = 0.2)
  expect_equal(attr(result, "alpha"), 0.2)
  expect_equal(attr(result, "n_significant"), sum(p_values < 0.2))
  expect_output(make_cld(obj, print_comp = TRUE), "T I-K")
  expect_error(make_cld(obj, sep = ":"), "custom sep")
  obj[[1]][1, "pval"] <- 0.2
  result <- make_cld(obj, alpha = 0.2)
  expect_desctools_pairs(result, obj[[1]][, "pval"], alpha = 0.2)
  expect_equal(attr(result, "n_significant"), sum(obj[[1]][, "pval"] < 0.2))
})

test_that("DescTools matrix and explicit group names preserve hyphenated pairs", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("K", "T-I", "T-II"))
  matrix_obj <- DescTools::ConoverTest(weight ~ group, data = data,
                                      method = "holm", out.list = FALSE)
  list_obj <- DescTools::ConoverTest(weight ~ group, data = data,
                                    method = "holm")
  expect_silent(matrix_result <- make_cld(matrix_obj))
  expect_silent(list_result <- make_cld(list_obj, group_names = levels(data$group)))
  expect_setequal(matrix_result$group, levels(data$group))
  expect_setequal(list_result$group, levels(data$group))
  expect_identical(attr(matrix_result, "method"), "ConoverTest")
  expect_equal(attr(matrix_result, "n_comparisons"), 3)
  expect_equal(attr(matrix_result, "n_significant"), attr(list_result, "n_significant"))

  pairs <- pval_matrix_to_df(matrix_obj[[1]])
  for (i in seq_len(nrow(pairs))) {
    for (result in list(matrix_result, list_result)) {
      letters <- setNames(result$cld, result$group)
      a <- strsplit(letters[[pairs$gr1[i]]], "", fixed = TRUE)[[1]]
      b <- strsplit(letters[[pairs$gr2[i]]], "", fixed = TRUE)[[1]]
      expect_identical(length(intersect(a, b)) > 0, pairs$p_values[i] >= 0.05)
    }
  }
  expect_error(make_cld(list_obj), "ambiguous")
  expect_error(make_cld(list_obj, group_names = c("K", "T-I")), "exactly one")
  expect_error(make_cld(list_obj, group_names = c("K", "K")), "duplicated")
  invalid_matrix <- matrix_obj
  rownames(invalid_matrix[[1]]) <- NULL
  expect_error(make_cld(invalid_matrix), "row and column names")
})

test_that("DescTools rejects group names that admit multiple splits", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("A", "B", "C"))
  obj <- DescTools::ConoverTest(weight ~ group, data = data)
  rownames(obj[[1]])[1] <- "A-B-C"
  expect_error(
    make_cld(obj, group_names = c("A", "B-C", "A-B", "C")),
    "exactly one pair"
  )
})

test_that("single-value DescTools output needs names unless a matrix exists", {
  skip_if_not_installed("DescTools")
  data <- subset(datasets::PlantGrowth, group != "trt2")
  data$group <- factor(as.character(data$group), levels = c("ctrl", "trt1"),
                       labels = c("K", "T-I"))
  conover <- DescTools::ConoverTest(weight ~ group, data = data, out.list = FALSE)
  expect_error(make_cld(conover), "group_names")
  expect_silent(result <- make_cld(conover, group_names = levels(data$group)))
  expect_setequal(result$group, levels(data$group))
  expect_equal(attr(result, "n_comparisons"), 1)

  dunn <- DescTools::DunnTest(weight ~ group, data = data, out.list = FALSE)
  expect_silent(result <- make_cld(dunn))
  expect_setequal(result$group, levels(data$group))
  expect_equal(attr(result, "n_comparisons"), 1)
})

test_that("DunnTest uses its p-value matrix for ambiguous hyphenated labels", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("K", "T-I", "T-II"))
  obj <- DescTools::DunnTest(weight ~ group, data = data)
  expect_silent(result <- make_cld(obj))
  expect_setequal(result$group, levels(data$group))
  expect_equal(attr(result, "n_significant"), sum(obj$pmat[lower.tri(obj$pmat)] < 0.05))
  obj[[1]][1, "pval"] <- 0.123456
  expect_error(make_cld(obj), "inconsistent with pmat")
})

test_that("DescTools matrix results retain missing tested comparisons", {
  skip_if_not_installed("DescTools")
  data <- desctools_test_data(c("A", "B", "C"))
  obj <- DescTools::ConoverTest(
    weight ~ group, data = data, out.list = FALSE
  )
  obj[[1]][2, 1] <- NA_real_

  expect_error(make_cld(obj), "p-values contain NA")
  expect_warning(
    result <- make_cld(obj, na_action = "omit", incomplete = "partial"),
    "1 comparison was omitted"
  )
  expect_equal(attr(result, "n_comparisons"), 2)
})
