#' Nested Cross-Fitting DML
#'
#' Perform nested cross-fitting to obtain robust nuisance estimates
#' and evaluate stability of causal estimates across outer folds.
#' Each outer fold trains a DML model on the training subset and
#' records the estimate, then aggregates results.
#'
#' @param data Harmonised GWAS data (data frame with required columns).
#' @param outer_folds Number of outer cross-validation folds. Default 5.
#' @param inner_folds Number of inner cross-fitting folds for each DML model.
#'   Passed to `run_dml()` as `n_folds`. Default 3.
#' @param learner Machine learning learner type. Supports `"ranger"`, `"glmnet"`,
#'   `"xgboost"`, `"ensemble"`, or `"auto"`. Default `"ranger"`.
#'
#' @return An object of class `optidml_result` (compatible with `print.optidml_result`)
#'   containing:
#'   \describe{
#'     \item{estimate}{Mean causal estimate across outer folds.}
#'     \item{se}{Standard deviation of estimates across outer folds.}
#'     \item{ci_lower}{95% confidence lower bound (mean ± 1.96 × sd).}
#'     \item{ci_upper}{95% confidence upper bound (mean ± 1.96 × sd).}
#'     \item{estimates}{Numeric vector of estimates from each outer fold.}
#'     \item{learner}{The learner used.}
#'     \item{n_folds}{Number of outer folds.}
#'   }
#' @export
nested_cv <- function(
    data,
    outer_folds = 5,
    inner_folds = 3,
    learner = "ranger"
) {

    # 不建议在包函数内固定随机种子，移除或改为可选
    # 如果确实需要可重复性，建议用户调用前自行 set.seed()
    # set.seed(123)

    folds <- sample(
        rep(1:outer_folds, length.out = nrow(data))
    )

    estimates <- numeric(outer_folds)

    for (i in seq_len(outer_folds)) {
        train <- data[folds != i, ]
        fit <- run_dml(
            train,
            n_folds = inner_folds,
            learner = learner
        )
        estimates[i] <- fit$estimate
    }

    out <- list(
        estimate = mean(estimates),
        se       = stats::sd(estimates),
        ci_lower = mean(estimates) - 1.96 * stats::sd(estimates),
        ci_upper = mean(estimates) + 1.96 * stats::sd(estimates),
        estimates = estimates,
        learner   = learner,
        n_folds   = outer_folds
    )

    class(out) <- "optidml_result"
    out
}
