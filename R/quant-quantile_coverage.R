#' Quantile interval coverage
#'
#' @description
#' `quantile_coverage()` computes the proportion of `truth` values that fall
#' within an interval defined by two predicted quantiles. By default, the
#' observed coverage is returned. If a `target` is given, the value returned is
#' the observed coverage minus the target coverage.
#'
#' @inheritParams weighted_interval_score
#'
#' @param lower,upper A single number in `[0, 1]` for the quantile levels that
#'   define the lower and upper limits of the interval. These must be among the
#'   quantile levels in `estimate`. If `NULL` (the default), the smallest and
#'   largest quantile levels in `estimate` are used, respectively. In that
#'   case, an error is thrown if the level is `0` or `1`.
#'
#' @param target The expected coverage. If `NA` (the default), no target is
#'   used and the raw (observed) coverage is returned. Otherwise, a single
#'   number in `(0, 1)` that is subtracted from the observed coverage. If
#'   `NULL`, the nominal coverage of the interval is used (`upper - lower`).
#'
#' @param na_rm A `logical` value indicating whether `NA` values should be
#'   stripped before the computation proceeds. A row is considered missing if
#'   `truth` or either of the interval limits is `NA`.
#'
#' @details
#' A `truth` value is covered when it is greater than or equal to the lower
#' limit and less than or equal to the upper limit.
#'
#' Quantile coverage is registered as a metric where the optimal value is 0.0
#' , with possible values between -1.0 and 1.0. This describes the results when
#' a `target` is used (a number or `NULL`): the target is subtracted from the
#' observed coverage and the range of possible values is
#' `[-target, 1 - target]`. A value of zero indicates that the observed
#' coverage matches the target. _Negative_ values indicate that the interval
#' covers fewer observations than expected (under-coverage) and _positive_
#' values indicate over-coverage.
#'
#' With the default of `target = NA`, the observed coverage is returned and
#' ranges from 0 to 1. In this case, zero is _not_ the optimal value. A
#' well-calibrated interval has an observed coverage that is close to the
#' expected rate (e.g., 0.90 for an interval between the 5% and 95%
#' quantiles). Set `target` when the metric is used to rank or optimize
#' models.
#'
#' @family quantile metrics
#' @seealso [All quantile metrics][quantile-metrics]
#'
#' @return
#' A `tibble` with columns `.metric`, `.estimator`, and `.estimate` and 1 row of
#' values.
#'
#' For grouped data frames, the number of rows returned will be the same as the
#' number of groups.
#'
#' For `quantile_coverage_vec()`, a single `numeric` value (or `NA`).
#'
#' @export
#' @examples
#' library(hardhat)
#'
#' quantile_levels <- c(0.05, 0.25, 0.5, 0.75, 0.95)
#' pred_values <- rbind(
#'   c(1.2, 2.1, 3.0, 3.9, 4.8),
#'   c(5.5, 6.4, 7.0, 7.6, 8.5),
#'   c(2.0, 2.9, 3.5, 4.1, 5.0),
#'   c(0.3, 1.1, 1.6, 2.1, 2.9)
#' )
#' example <- dplyr::tibble(
#'   preds = quantile_pred(pred_values, quantile_levels),
#'   truth = c(3.3, 9.1, 2.7, 1.0)
#' )
#'
#' # Observed coverage of the interval between the 5% and 95% quantiles
#' quantile_coverage(example, truth, preds)
#'
#' # Use the interquartile range instead
#' quantile_coverage(example, truth, preds, lower = 0.25, upper = 0.75)
#'
#' # Difference from the nominal coverage of the interval (90%)
#' quantile_coverage(example, truth, preds, target = NULL)
#'
#' # Difference from a specific expected coverage
#' quantile_coverage(example, truth, preds, target = 0.95)
#'
#' quantile_coverage_vec(example$truth, example$preds)
quantile_coverage <- function(data, ...) {
  UseMethod("quantile_coverage")
}
quantile_coverage <- new_quantile_metric(
  quantile_coverage,
  direction = "zero",
  range = c(-1, 1)
)

#' @rdname quantile_coverage
#' @export
quantile_coverage.data.frame <- function(
  data,
  truth,
  estimate,
  lower = NULL,
  upper = NULL,
  target = NA,
  na_rm = TRUE,
  case_weights = NULL,
  ...
) {
  quantile_metric_summarizer(
    name = "quantile_coverage",
    fn = quantile_coverage_vec,
    data = data,
    truth = !!enquo(truth),
    estimate = !!enquo(estimate),
    na_rm = na_rm,
    case_weights = !!enquo(case_weights),
    fn_options = list(
      lower = lower,
      upper = upper,
      target = target
    )
  )
}

#' @export
#' @rdname quantile_coverage
quantile_coverage_vec <- function(
  truth,
  estimate,
  lower = NULL,
  upper = NULL,
  target = NA,
  na_rm = TRUE,
  case_weights = NULL,
  ...
) {
  check_bool(na_rm)
  check_quantile_metric(truth, estimate, case_weights)
  check_number_decimal(lower, min = 0, max = 1, allow_null = TRUE)
  check_number_decimal(upper, min = 0, max = 1, allow_null = TRUE)
  check_coverage_target(target)

  quantile_levels <- hardhat::extract_quantile_levels(estimate)

  lower_index <- coverage_level_index(
    lower,
    quantile_levels,
    default = which.min(quantile_levels),
    arg = "lower"
  )
  upper_index <- coverage_level_index(
    upper,
    quantile_levels,
    default = which.max(quantile_levels),
    arg = "upper"
  )

  lower <- quantile_levels[lower_index]
  upper <- quantile_levels[upper_index]

  if (lower >= upper) {
    cli::cli_abort(
      "{.arg lower} ({lower}) must be less than {.arg upper} ({upper})."
    )
  }

  if (is.null(target)) {
    target <- upper - lower
  }

  estimate <- as.matrix(estimate)
  lower_limit <- estimate[, lower_index]
  upper_limit <- estimate[, upper_index]

  covered <- as.numeric(truth >= lower_limit & truth <= upper_limit)
  # `&` returns `FALSE`, not `NA`, when one side is `FALSE` and the other is
  # missing
  covered[is.na(lower_limit) | is.na(upper_limit)] <- NA_real_

  if (na_rm) {
    result <- yardstick_remove_missing(truth, covered, case_weights)

    truth <- result$truth
    covered <- result$estimate
    case_weights <- result$case_weights
  } else if (yardstick_any_missing(truth, covered, case_weights)) {
    return(NA_real_)
  }

  coverage <- yardstick_mean(covered, case_weights = case_weights)

  if (is.na(target)) {
    return(coverage)
  }

  coverage - target
}

coverage_level_index <- function(
  level,
  quantile_levels,
  default,
  arg,
  call = caller_env()
) {
  if (is.null(level)) {
    default_level <- quantile_levels[default]
    if (default_level <= 0 || default_level >= 1) {
      cli::cli_abort(
        c(
          "The default for {.arg {arg}} is the quantile level
          {default_level}, which cannot be used as a default interval limit.",
          "i" = "Set {.arg {arg}} to one of the quantile levels in
          {.arg estimate}: {quantile_levels}."
        ),
        call = call
      )
    }
    return(default)
  }

  # Levels such as `1 - 0.95` do not match `0.05` exactly
  index <- which(abs(quantile_levels - level) < sqrt(.Machine$double.eps))

  if (length(index) == 0) {
    cli::cli_abort(
      c(
        "{.arg {arg}} ({level}) is not one of the quantile levels in
        {.arg estimate}.",
        "i" = "Available levels: {quantile_levels}."
      ),
      call = call
    )
  }

  index[1]
}

check_coverage_target <- function(
  target,
  arg = caller_arg(target),
  call = caller_env()
) {
  check_number_decimal(
    target,
    min = 0,
    max = 1,
    allow_na = TRUE,
    allow_null = TRUE,
    arg = arg,
    call = call
  )

  if (is.null(target) || is.na(target)) {
    return(invisible(NULL))
  }

  if (target <= 0 || target >= 1) {
    cli::cli_abort(
      "{.arg {arg}} must be a number in (0, 1), `NA`, or `NULL`, not {target}.",
      call = call
    )
  }

  invisible(NULL)
}
