#' Bayesian model averaging DML
#'
#' @param data Harmonised data.
#' @param learners Learners.
#'
#' @return BMA-DML result.
#' @export

bma_dml <- function(
    data,
    learners = c("ranger", "glmnet", "xgboost")
){

    fits <- lapply(
        learners,
        function(x){
            try(run_dml(data, learner = x), silent = TRUE)
        }
    )

    names(fits) <- learners

    fits <- fits[
        !vapply(fits, inherits, logical(1), "try-error")
    ]

    est <- vapply(fits, function(x) x$estimate, numeric(1))
    se  <- vapply(fits, function(x) x$se, numeric(1))

    weight <- 1 / pmax(se^2, 1e-8)
    weight <- weight / sum(weight)

    bma_est <- sum(est * weight)
    bma_se  <- sqrt(sum((weight^2) * (se^2)))

    list(
        estimate = bma_est,
        se = bma_se,
        ci_lower = bma_est - 1.96 * bma_se,
        ci_upper = bma_est + 1.96 * bma_se,
        weights = weight,
        models = fits
    )
}
