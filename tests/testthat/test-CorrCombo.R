# tests/testthat/test-CorrCombo.R

test_that("CorrCombo properties are correctly set", {
  combo <- CorrCombo(
               subset_list = list(c("A", "B"), c("C", "D")),
               avg_corr = c(0.1, 0.2),
               min_corr = c(0.05, 0.1),
               max_corr = c(0.2, 0.3),
               var_names = c("A", "B", "C", "D"),
               threshold = 0.5,
               forced_in = "A",
               search_type = "els",
               n_rows_used = 100L)
  expect_true(inherits(combo, "CorrCombo"))
  expect_equal(length(combo@subset_list), 2)
  expect_equal(combo@search_type, "els")
})

test_that("CorrCombo() validator rejects non-scalar threshold/search_type/cor_method (#114)", {
  # Regression test for #114: the validator only checked avg_corr/min_corr/
  # max_corr's lengths against subset_list, so a vectorized threshold or an
  # invalid search_type built successfully and produced garbled print()
  # output instead of erroring at construction.
  base_args <- list(
    subset_list = list(c("A", "B"), c("A", "C")),
    avg_corr = c(0.2, 0.3),
    min_corr = c(0.1, 0.2),
    max_corr = c(0.3, 0.4),
    var_names = c("A", "B", "C"),
    n_rows_used = 5L
  )

  expect_error(
    do.call(CorrCombo, c(base_args, list(threshold = c(0.1, 0.9), search_type = "els"))),
    "threshold must be a single numeric value"
  )
  expect_error(
    do.call(CorrCombo, c(base_args, list(threshold = 0.1, search_type = "not_a_real_method"))),
    "search_type must be a single string"
  )
  expect_error(
    do.call(CorrCombo, c(base_args, list(threshold = 0.1, search_type = c("els", "bron-kerbosch")))),
    "search_type must be a single string"
  )
  expect_error(
    do.call(CorrCombo, c(base_args, list(threshold = 0.1, search_type = "els", cor_method = c("pearson", "spearman")))),
    "cor_method must be a single string"
  )
})

test_that("show() method prints a summary for non-empty CorrCombo", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2", "X3")),
               avg_corr = 0.1,
               min_corr = 0.05,
               max_corr = 0.2,
               var_names = paste0("X", 1:5),
               threshold = 0.4,
               forced_in = "X1",
               search_type = "els",
               n_rows_used = 100L)
  expect_output(print(combo), "CorrCombo object")
  expect_output(print(combo), "X1, X2, X3")
})

test_that("show() method handles empty CorrCombo", {
  combo <- CorrCombo(
               subset_list = list(),
               avg_corr = numeric(),
               min_corr = numeric(),
               max_corr = numeric(),
               var_names = letters[1:5],
               threshold = 0.4,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 5L)
  expect_output(print(combo), "No valid subsets found")
})

test_that("show() prints use_pivot when set for bron-kerbosch", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2")),
               avg_corr = 0.2,
               min_corr = 0.2,
               max_corr = 0.2,
               var_names = c("X1", "X2", "X3", "X4"),
               threshold = 0.5,
               forced_in = "X1",
               search_type = "bron-kerbosch",
               n_rows_used = 4L)
  attr(combo, "use_pivot") <- TRUE
  expect_output(print(combo), "bron-kerbosch")
})

test_that("summary() reports aggregate stats across all subsets, distinct from print() (#57)", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2", "X3"), c("X1", "X2"), c("X3", "X4")),
               avg_corr = c(0.1, 0.2, 0.3),
               min_corr = c(0.05, 0.15, 0.25),
               max_corr = c(0.2, 0.25, 0.35),
               var_names = paste0("X", 1:4),
               threshold = 0.4,
               forced_in = "X1",
               search_type = "els",
               cor_method = "pearson",
               n_rows_used = 50L)

  s <- summary(combo)
  expect_s3_class(s, "summary.CorrCombo")
  expect_equal(s$n_subsets, 3L)
  expect_equal(s$size_range, c(2L, 3L))
  expect_equal(s$size_median, 2)
  expect_equal(s$avg_corr_range, c(0.1, 0.3))
  expect_equal(s$n_max_size, 1L)

  expect_output(print(s), "CorrCombo summary")
  expect_output(print(s), "min 2, median 2.0, max 3")
})

test_that("summary() handles an empty CorrCombo", {
  combo <- CorrCombo(
               subset_list = list(),
               avg_corr = numeric(),
               min_corr = numeric(),
               max_corr = numeric(),
               var_names = letters[1:5],
               threshold = 0.4,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 5L)

  s <- summary(combo)
  expect_equal(s$n_subsets, 0L)
  expect_output(print(s), "0 maximal subsets")
})

test_that("as.data.frame() returns a padded data frame", {
  combo <- CorrCombo(
               subset_list = list(c("A", "B"), c("C", "D", "E")),
               avg_corr = c(0.1, 0.2),
               min_corr = c(0.1, 0.2),
               max_corr = c(0.1, 0.2),
               var_names = LETTERS[1:5],
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 5L)
  df <- as.data.frame(combo)
  expect_equal(nrow(df), 2)
  expect_equal(ncol(df), 3)
  expect_named(df, c("VarName01", "VarName02", "VarName03"))
})

test_that("as.data.frame() returns empty data frame for empty CorrCombo", {
  combo <- CorrCombo(
               subset_list = list(),
               avg_corr = numeric(),
               min_corr = numeric(),
               max_corr = numeric(),
               var_names = character(),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 0L)
  df <- as.data.frame(combo)
  expect_true(is.data.frame(df))
  expect_equal(nrow(df), 0)
})

test_that("CorrCombo allows empty forced_in", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2")),
               avg_corr = 0.3,
               min_corr = 0.3,
               max_corr = 0.3,
               var_names = c("X1", "X2"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 2L)
  expect_equal(combo@forced_in, character())
})

test_that("as.data.frame handles variable names with special characters", {
  combo <- CorrCombo(
               subset_list = list(c("x_1", "x-2")),
               avg_corr = 0.2,
               min_corr = 0.2,
               max_corr = 0.2,
               var_names = c("x_1", "x-2", "x.3"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "bron-kerbosch",
               n_rows_used = 3L)
  df <- as.data.frame(combo)
  expect_equal(df$VarName01[1], "x_1")
  expect_equal(df$VarName02[1], "x-2")
})

test_that("show() truncates long variable strings gracefully", {
  vars <- paste0("V", 1:20)
  combo <- CorrCombo(
               subset_list = list(vars),
               avg_corr = 0.5,
               min_corr = 0.1,
               max_corr = 0.9,
               var_names = vars,
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 20L)
  expect_output(print(combo), "...")
})

test_that("show() truncates the post-abbreviation string past 32 characters (#82)", {
  # With short names ("V1, V2, ..."), the >6-variables abbreviation alone
  # already fits under 32 characters, so this exercises a different branch:
  # long names push the abbreviated 6-variable string itself past 32
  # characters, requiring the second substr()-based truncation.
  vars <- paste0("LongVariableName", sprintf("%02d", 1:10))
  abbreviated <- paste(c(vars[1:6], "..."), collapse = ", ")
  expect_true(nchar(abbreviated) > 32)

  combo <- CorrCombo(
               subset_list = list(vars),
               avg_corr = 0.5,
               min_corr = 0.1,
               max_corr = 0.9,
               var_names = vars,
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 20L)

  output <- capture.output(print(combo))
  combo_line <- output[grepl("^\\s*\\[ ?1\\]", output)]
  expect_length(combo_line, 1)
  # 6-variable abbreviation (123 chars) truncated a second time to
  # substr(., 1, 29) + "..." (32 chars), not the full abbreviated string.
  expect_match(combo_line, "LongVariableName01, LongVaria\\.\\.\\.", fixed = FALSE)
  expect_false(grepl("LongVariableName06", combo_line, fixed = TRUE))
})

test_that("CorrCombo construction fails with mismatched property lengths", {
  expect_error(
    CorrCombo(
        subset_list = list(c("A", "B"), c("C", "D")),
        avg_corr = c(0.3),  # too short
        min_corr = c(0.1, 0.2),
        max_corr = c(0.5, 0.6),
        var_names = LETTERS[1:4],
        threshold = 0.5,
        forced_in = character(),
        search_type = "els",
        n_rows_used = 4L
    ),
    "avg_corr.*subset_list length"
  )
})

test_that("CorrCombo constructs successfully when property lengths match", {
  obj <- CorrCombo(
             subset_list = list(c("A", "B")),
             avg_corr = 0.3,
             min_corr = 0.1,
             max_corr = 0.5,
             var_names = c("A", "B"),
             threshold = 0.5,
             forced_in = character(),
             search_type = "bron-kerbosch",
             n_rows_used = 2L)
  expect_true(inherits(obj, "CorrCombo"))
})

test_that("conversion to data.frame retains row names", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2"), c("X3")),
               avg_corr = c(0.2, 0.3),
               min_corr = c(0.1, 0.2),
               max_corr = c(0.5, 0.6),
               var_names = c("X1", "X2", "X3"),
               threshold = 0.4,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 3L)
  df <- as.data.frame(combo, row.names = c("Subset_1", "Subset_2"))
  expect_equal(rownames(df), c("Subset_1", "Subset_2"))
})

# ===========================================================================
# Additional coverage tests for CorrCombo.R
# ===========================================================================

test_that("show() method displays assoc_methods_used when set", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2")),
               avg_corr = 0.15,
               min_corr = 0.10,
               max_corr = 0.20,
               var_names = c("X1", "X2", "X3"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               cor_method = "mixed",
               n_rows_used = 10L)

  # Add assoc_methods_used attribute
  attr(combo, "assoc_methods_used") <- list(
    numeric_numeric = "pearson",
    numeric_factor = "eta",
    factor_factor = "cramersv"
  )

  # Should display AssocMethod line
  expect_output(print(combo), "AssocMethod")
  expect_output(print(combo), "pearson")
})

test_that("show() method wraps long assoc_methods lines", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2")),
               avg_corr = 0.15,
               min_corr = 0.10,
               max_corr = 0.20,
               var_names = c("X1", "X2", "X3"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               cor_method = "mixed",
               n_rows_used = 10L)

  # Add many assoc_methods to force wrapping
  attr(combo, "assoc_methods_used") <- list(
    numeric_numeric = "pearson",
    numeric_ordered = "spearman",
    ordered_numeric = "spearman",
    numeric_factor = "eta",
    factor_numeric = "eta",
    ordered_ordered = "spearman",
    ordered_factor = "cramersv",
    factor_ordered = "cramersv",
    factor_factor = "cramersv"
  )

  # Should still display without error
  expect_output(print(combo), "AssocMethod")
})

test_that("show() displays more than 5 combinations message", {
  # Create combo with > 5 subsets
  subsets <- lapply(1:10, function(i) paste0("V", c(i, i + 10)))
  avg_corrs <- runif(10, 0.1, 0.3)

  combo <- CorrCombo(
               subset_list = subsets,
               avg_corr = avg_corrs,
               min_corr = avg_corrs - 0.05,
               max_corr = avg_corrs + 0.05,
               var_names = paste0("V", 1:20),
               threshold = 0.5,
               forced_in = character(),
               search_type = "bron-kerbosch",
               n_rows_used = 20L)

  # Should show "... (X more combinations)"
  expect_output(print(combo), "more combinations")
})

test_that("show() displays forced_in variables", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2", "X3")),
               avg_corr = 0.2,
               min_corr = 0.1,
               max_corr = 0.3,
               var_names = c("X1", "X2", "X3"),
               threshold = 0.5,
               forced_in = c("X1", "X2"),
               search_type = "els",
               n_rows_used = 10L)

  expect_output(print(combo), "Forced-in")
  expect_output(print(combo), "X1")
})

test_that("show() displays use_pivot attribute for bron-kerbosch", {
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2")),
               avg_corr = 0.2,
               min_corr = 0.2,
               max_corr = 0.2,
               var_names = c("X1", "X2"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "bron-kerbosch",
               n_rows_used = 5L)

  attr(combo, "use_pivot") <- FALSE

  expect_output(print(combo), "Pivot")
  expect_output(print(combo), "FALSE")
})

test_that("CorrCombo validity check for min_corr length mismatch", {
  expect_error(
    CorrCombo(
        subset_list = list(c("A", "B"), c("C", "D")),
        avg_corr = c(0.3, 0.4),
        min_corr = c(0.1),  # Length mismatch
        max_corr = c(0.5, 0.6),
        var_names = LETTERS[1:4],
        threshold = 0.5,
        forced_in = character(),
        search_type = "els",
        n_rows_used = 4L),
    "min_corr.*subset_list length"
  )
})

test_that("CorrCombo validity check for max_corr length mismatch", {
  expect_error(
    CorrCombo(
        subset_list = list(c("A", "B"), c("C", "D")),
        avg_corr = c(0.3, 0.4),
        min_corr = c(0.1, 0.2),
        max_corr = c(0.5),  # Length mismatch
        var_names = LETTERS[1:4],
        threshold = 0.5,
        forced_in = character(),
        search_type = "els",
        n_rows_used = 4L),
    "max_corr.*subset_list length"
  )
})

test_that("CorrCombo allows empty numeric vectors for stats when subset_list empty", {
  # Valid case: empty subset_list with empty stats vectors
  combo <- CorrCombo(
               subset_list = list(),
               avg_corr = numeric(0),
               min_corr = numeric(0),
               max_corr = numeric(0),
               var_names = c("A", "B"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 2L)

  expect_true(inherits(combo, "CorrCombo"))
  expect_equal(length(combo@subset_list), 0)
})

test_that("as.data.frame handles two-element subsets", {
  # Test with subsets that have 2 elements each (avoids edge case with single-element)
  combo <- CorrCombo(
               subset_list = list(c("X1", "X2"), c("X3", "X4")),
               avg_corr = c(0.1, 0.2),
               min_corr = c(0.1, 0.2),
               max_corr = c(0.1, 0.2),
               var_names = c("X1", "X2", "X3", "X4"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 4L)

  df <- as.data.frame(combo)
  expect_equal(nrow(df), 2)
  expect_equal(ncol(df), 2)
})

test_that("as.data.frame handles subsets with varying lengths", {
  combo <- CorrCombo(
               subset_list = list(c("A"), c("B", "C"), c("D", "E", "F")),
               avg_corr = c(0, 0.1, 0.2),
               min_corr = c(0, 0.05, 0.1),
               max_corr = c(0, 0.15, 0.3),
               var_names = LETTERS[1:6],
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 6L)

  df <- as.data.frame(combo)

  # Should have 3 rows, 3 columns (max length of subsets)
  expect_equal(nrow(df), 3)
  expect_equal(ncol(df), 3)

  # First row should have NA padding
  expect_equal(df$VarName01[1], "A")
  expect_true(is.na(df$VarName02[1]))
  expect_true(is.na(df$VarName03[1]))
})

test_that("show() displays variable names with truncation correctly", {
  # Create subset with exactly at the truncation boundary
  vars <- paste0("V", 1:7)  # More than max_vars_display (6)
  combo <- CorrCombo(
               subset_list = list(vars),
               avg_corr = 0.3,
               min_corr = 0.1,
               max_corr = 0.5,
               var_names = vars,
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 10L)

  expect_output(print(combo), "\\.\\.\\.")
})

test_that("show() handles cor_method display", {
  combo <- CorrCombo(
               subset_list = list(c("A", "B")),
               avg_corr = 0.2,
               min_corr = 0.1,
               max_corr = 0.3,
               var_names = c("A", "B"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               cor_method = "spearman",
               n_rows_used = 10L)

  expect_output(print(combo), "Correlation")
  expect_output(print(combo), "spearman")
})

# ===========================================================================
# Additional edge case tests for CorrCombo
# ===========================================================================

test_that("show() displays only one variable per subset correctly", {
  # Test when subset contains exactly 2 variables (the boundary case)
  combo <- CorrCombo(
               subset_list = list(c("A", "B")),
               avg_corr = 0.2,
               min_corr = 0.2,
               max_corr = 0.2,
               var_names = c("A", "B"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 2L)

  expect_output(print(combo), "A, B")
})

test_that("show() handles exactly 5 subsets without more message", {
  subsets <- lapply(1:5, function(i) c(paste0("V", i), paste0("V", i + 5)))
  avg_corrs <- runif(5, 0.1, 0.3)

  combo <- CorrCombo(
               subset_list = subsets,
               avg_corr = avg_corrs,
               min_corr = avg_corrs - 0.05,
               max_corr = avg_corrs + 0.05,
               var_names = paste0("V", 1:10),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 10L)

  # Should NOT show "more combinations" with exactly 5
  output <- capture.output(print(combo))
  expect_false(any(grepl("more combinations", output)))
})

test_that("as.data.frame with optional parameter works", {
  combo <- CorrCombo(
               subset_list = list(c("A", "B"), c("C", "D")),
               avg_corr = c(0.1, 0.2),
               min_corr = c(0.1, 0.2),
               max_corr = c(0.1, 0.2),
               var_names = LETTERS[1:4],
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               n_rows_used = 4L)

  df <- as.data.frame(combo, optional = TRUE)
  expect_s3_class(df, "data.frame")
})

test_that("CorrCombo cor_method property is accessible", {
  combo <- CorrCombo(
               subset_list = list(c("A", "B")),
               avg_corr = 0.2,
               min_corr = 0.1,
               max_corr = 0.3,
               var_names = c("A", "B"),
               threshold = 0.5,
               forced_in = character(),
               search_type = "els",
               cor_method = "kendall",
               n_rows_used = 10L)

  expect_equal(combo@cor_method, "kendall")
})

test_that("as.data.frame() returns one row per subset when every subset is a single variable", {
  m <- matrix(0.9, 3, 3, dimnames = list(c("a", "b", "c"), c("a", "b", "c")))
  diag(m) <- 1
  res <- MatSelect(m, threshold = 0.5)
  expect_length(res@subset_list, 3)

  df <- as.data.frame(res)
  expect_equal(dim(df), c(3L, 1L))
  expect_equal(df$VarName01, c("a", "b", "c"))
})
