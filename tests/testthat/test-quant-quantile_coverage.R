coverage_example <- function() {
  dplyr::tibble(
    preds = hardhat::quantile_pred(
      rbind(
        c(1.2, 2.1, 3.0, 3.9, 4.8),
        c(5.5, 6.4, 7.0, 7.6, 8.5),
        c(2.0, 2.9, 3.5, 4.1, 5.0),
        c(0.3, 1.1, 1.6, 2.1, 2.9)
      ),
      c(0.05, 0.25, 0.5, 0.75, 0.95)
    ),
    truth = c(3.3, 9.1, 2.7, 1.0)
  )
}

test_that("Calculations are correct", {
  example <- coverage_example()

  expect_equal(
    quantile_coverage_vec(example$truth, example$preds),
    3 / 4
  )

  expect_equal(
    quantile_coverage_vec(
      example$truth,
      example$preds,
      lower = 0.25,
      upper = 0.75
    ),
    1 / 4
  )

  expect_equal(
    quantile_coverage_vec(example$truth, example$preds, upper = 0.5),
    2 / 4
  )

  expect_equal(
    quantile_coverage_vec(example$truth, example$preds, lower = 1 - 0.75),
    1 / 4
  )
})

test_that("interval limits are inclusive", {
  preds <- hardhat::quantile_pred(rbind(1:3, 1:3, 1:3), c(0.1, 0.5, 0.9))

  expect_equal(
    quantile_coverage_vec(c(1, 3, 3.1), preds),
    2 / 3
  )
})

test_that("target argument works", {
  example <- coverage_example()

  expect_equal(
    quantile_coverage_vec(example$truth, example$preds, target = 0.95),
    3 / 4 - 0.95
  )
})

test_that("target = NA returns the observed coverage", {
  example <- coverage_example()

  expect_identical(
    quantile_coverage_vec(example$truth, example$preds, target = NA),
    quantile_coverage_vec(example$truth, example$preds)
  )
  expect_equal(
    quantile_coverage_vec(example$truth, example$preds, target = NA_real_),
    3 / 4
  )
})

test_that("target = NULL uses the nominal coverage", {
  example <- coverage_example()

  expect_equal(
    quantile_coverage_vec(example$truth, example$preds, target = NULL),
    3 / 4 - 0.90
  )
  expect_equal(
    quantile_coverage(
      example,
      truth,
      preds,
      lower = 0.25,
      upper = 0.75,
      target = NULL
    )[[".estimate"]],
    1 / 4 - 0.50
  )
})

test_that("All interfaces gives the same results", {
  example <- coverage_example()

  expect_identical(
    quantile_coverage(example, truth = truth, estimate = preds)[[".estimate"]],
    quantile_coverage_vec(example$truth, example$preds)
  )

  expect_identical(
    quantile_coverage(
      example,
      truth = truth,
      estimate = preds,
      lower = 0.25,
      upper = 0.75,
      target = 0.6
    )[[".estimate"]],
    quantile_coverage_vec(
      example$truth,
      example$preds,
      lower = 0.25,
      upper = 0.75,
      target = 0.6
    )
  )
})

test_that("works with grouped data", {
  example <- coverage_example()
  example$group <- c("a", "a", "b", "b")

  res <- quantile_coverage(dplyr::group_by(example, group), truth, preds)

  expect_identical(res$group, c("a", "b"))
  expect_equal(res$.estimate, c(1 / 2, 1))
})

test_that("Calculations handles NAs", {
  example <- coverage_example()
  example$truth[1] <- NA

  expect_equal(
    quantile_coverage_vec(example$truth, example$preds),
    2 / 3
  )
  expect_identical(
    quantile_coverage_vec(example$truth, example$preds, na_rm = FALSE),
    NA_real_
  )

  # truth is above the upper limit while the lower limit is missing
  preds_na <- hardhat::quantile_pred(
    rbind(c(NA, 2, 3), c(1, 2, 3), c(1, 2, 3)),
    c(0.1, 0.5, 0.9)
  )
  truth <- c(4, 2, 4)

  expect_equal(
    quantile_coverage_vec(truth, preds_na),
    1 / 2
  )
  expect_identical(
    quantile_coverage_vec(truth, preds_na, na_rm = FALSE),
    NA_real_
  )
  expect_equal(
    quantile_coverage_vec(truth, preds_na, lower = 0.5, na_rm = FALSE),
    1 / 3
  )
})

test_that("Case weights calculations are correct", {
  example <- coverage_example()
  example$weights <- c(1, 2, 1, 0)

  expect_equal(
    quantile_coverage_vec(
      truth = example$truth,
      estimate = example$preds,
      case_weights = example$weights
    ),
    2 / 4
  )

  expect_equal(
    quantile_coverage(example, truth, preds, case_weights = weights)[[
      ".estimate"
    ]],
    2 / 4
  )
})

test_that("works with hardhat case weights", {
  example <- coverage_example()

  imp_wgt <- hardhat::importance_weights(c(1, 2, 1, 0))
  freq_wgt <- hardhat::frequency_weights(c(1, 2, 1, 0))

  expect_equal(
    quantile_coverage_vec(
      truth = example$truth,
      estimate = example$preds,
      case_weights = imp_wgt
    ),
    2 / 4
  )

  expect_equal(
    quantile_coverage_vec(
      truth = example$truth,
      estimate = example$preds,
      case_weights = freq_wgt
    ),
    2 / 4
  )
})

test_that("default levels of 0 or 1 error", {
  preds <- hardhat::quantile_pred(rbind(1:3, 2:4), c(0, 0.5, 1))
  truth <- c(2, 3)

  expect_snapshot(error = TRUE, quantile_coverage_vec(truth, preds))
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(truth, preds, lower = 0.5)
  )
  expect_snapshot(
    error = TRUE,
    quantile_coverage(dplyr::tibble(truth = truth, preds = preds), truth, preds)
  )

  expect_equal(
    quantile_coverage_vec(truth, preds, lower = 0, upper = 0.5),
    1
  )
})

test_that("lower and upper must be quantile levels in estimate", {
  example <- coverage_example()

  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(example$truth, example$preds, lower = 0.1)
  )
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(example$truth, example$preds, upper = 0.9)
  )
})

test_that("lower must be less than upper", {
  example <- coverage_example()

  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(
      example$truth,
      example$preds,
      lower = 0.75,
      upper = 0.25
    )
  )
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(
      example$truth,
      example$preds,
      lower = 0.5,
      upper = 0.5
    )
  )

  one_level <- hardhat::quantile_pred(matrix(1:2), 0.5)
  expect_snapshot(error = TRUE, quantile_coverage_vec(c(1, 2), one_level))
})

test_that("lower, upper, and target argument checks", {
  example <- coverage_example()

  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(example$truth, example$preds, lower = "a")
  )
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(example$truth, example$preds, upper = 1.5)
  )
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(example$truth, example$preds, upper = c(0.75, 0.95))
  )
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(example$truth, example$preds, target = 1)
  )
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(example$truth, example$preds, target = 0)
  )
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(example$truth, example$preds, target = "a")
  )
})

test_that("na_rm argument check", {
  expect_snapshot(
    error = TRUE,
    quantile_coverage_vec(1, 1, na_rm = "yes")
  )
})

test_that("works with metric_set() and metric_tweak()", {
  example <- coverage_example()

  coverage_50 <- metric_tweak(
    "coverage_50",
    quantile_coverage,
    lower = 0.25,
    upper = 0.75
  )
  set <- metric_set(quantile_coverage, coverage_50, weighted_interval_score)
  res <- set(example, truth = truth, estimate = preds)

  expect_s3_class(set, "quantile_metric_set")
  expect_identical(
    res$.metric,
    c("quantile_coverage", "coverage_50", "weighted_interval_score")
  )
  expect_equal(res$.estimate[1:2], c(3 / 4, 1 / 4))
})

test_that("range values are correct", {
  direction <- metric_direction(quantile_coverage)
  range <- metric_range(quantile_coverage)
  perfect <- 0

  quantile_levels <- c(0.25, 0.5, 0.75)
  truth <- c(1, 2, 6, 7)
  perfect_pred <- hardhat::quantile_pred(
    rbind(c(0, 1, 2), c(1, 2, 3), c(3, 4, 5), c(4, 5, 6)),
    quantile_levels
  )
  off_pred <- hardhat::quantile_pred(
    rbind(c(2, 3, 4), c(3, 4, 5), c(3, 4, 5), c(4, 5, 6)),
    quantile_levels
  )

  expect_identical(direction, "zero")
  expect_equal(
    quantile_coverage_vec(truth, perfect_pred, target = NULL),
    perfect
  )

  off <- quantile_coverage_vec(truth, off_pred, target = NULL)
  expect_gt(abs(off), perfect)
  expect_gte(off, range[1])
  expect_lte(off, range[2])

  raw <- quantile_coverage_vec(truth, off_pred)
  expect_gte(raw, range[1])
  expect_lte(raw, range[2])
})
