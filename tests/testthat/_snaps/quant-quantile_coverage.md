# default levels of 0 or 1 error

    Code
      quantile_coverage_vec(truth, preds)
    Condition
      Error in `quantile_coverage_vec()`:
      ! The default for `lower` is the quantile level 0, which cannot be used as a default interval limit.
      i Set `lower` to one of the quantile levels in `estimate`: 0, 0.5, and 1.

---

    Code
      quantile_coverage_vec(truth, preds, lower = 0.5)
    Condition
      Error in `quantile_coverage_vec()`:
      ! The default for `upper` is the quantile level 1, which cannot be used as a default interval limit.
      i Set `upper` to one of the quantile levels in `estimate`: 0, 0.5, and 1.

---

    Code
      quantile_coverage(dplyr::tibble(truth = truth, preds = preds), truth, preds)
    Condition
      Error in `quantile_coverage()`:
      ! The default for `lower` is the quantile level 0, which cannot be used as a default interval limit.
      i Set `lower` to one of the quantile levels in `estimate`: 0, 0.5, and 1.

# lower and upper must be quantile levels in estimate

    Code
      quantile_coverage_vec(example$truth, example$preds, lower = 0.1)
    Condition
      Error in `quantile_coverage_vec()`:
      ! `lower` (0.1) is not one of the quantile levels in `estimate`.
      i Available levels: 0.05, 0.25, 0.5, 0.75, and 0.95.

---

    Code
      quantile_coverage_vec(example$truth, example$preds, upper = 0.9)
    Condition
      Error in `quantile_coverage_vec()`:
      ! `upper` (0.9) is not one of the quantile levels in `estimate`.
      i Available levels: 0.05, 0.25, 0.5, 0.75, and 0.95.

# lower must be less than upper

    Code
      quantile_coverage_vec(example$truth, example$preds, lower = 0.75, upper = 0.25)
    Condition
      Error in `quantile_coverage_vec()`:
      ! `lower` (0.75) must be less than `upper` (0.25).

---

    Code
      quantile_coverage_vec(example$truth, example$preds, lower = 0.5, upper = 0.5)
    Condition
      Error in `quantile_coverage_vec()`:
      ! `lower` (0.5) must be less than `upper` (0.5).

---

    Code
      quantile_coverage_vec(c(1, 2), one_level)
    Condition
      Error in `quantile_coverage_vec()`:
      ! `lower` (0.5) must be less than `upper` (0.5).

# lower, upper, and target argument checks

    Code
      quantile_coverage_vec(example$truth, example$preds, lower = "a")
    Condition
      Error in `quantile_coverage_vec()`:
      ! `lower` must be a number or `NULL`, not the string "a".

---

    Code
      quantile_coverage_vec(example$truth, example$preds, upper = 1.5)
    Condition
      Error in `quantile_coverage_vec()`:
      ! `upper` must be a number between 0 and 1 or `NULL`, not the number 1.5.

---

    Code
      quantile_coverage_vec(example$truth, example$preds, upper = c(0.75, 0.95))
    Condition
      Error in `quantile_coverage_vec()`:
      ! `upper` must be a number or `NULL`, not a double vector.

---

    Code
      quantile_coverage_vec(example$truth, example$preds, target = 1)
    Condition
      Error in `quantile_coverage_vec()`:
      ! `target` must be a number in (0, 1), `NA`, or `NULL`, not 1.

---

    Code
      quantile_coverage_vec(example$truth, example$preds, target = 0)
    Condition
      Error in `quantile_coverage_vec()`:
      ! `target` must be a number in (0, 1), `NA`, or `NULL`, not 0.

---

    Code
      quantile_coverage_vec(example$truth, example$preds, target = "a")
    Condition
      Error in `quantile_coverage_vec()`:
      ! `target` must be a number, `NA`, or `NULL`, not the string "a".

# na_rm argument check

    Code
      quantile_coverage_vec(1, 1, na_rm = "yes")
    Condition
      Error in `quantile_coverage_vec()`:
      ! `na_rm` must be `TRUE` or `FALSE`, not the string "yes".

