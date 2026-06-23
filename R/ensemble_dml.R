#' Ensemble DML estimator
#'
#' Combines multiple learners with equal weights.
#'
#' @param data Data for DML.
#' @return An `optidml_result` object.
#' @export
ensemble_dml <- function(data) {
    r1 <- run_dml(data, learner = "ranger")
    r2 <- run_dml(data, learner = "xgboost")
    r3 <- run_dml(data, learner = "glmnet")
    
    est <- mean(c(r1$estimate, r2$estimate, r3$estimate))
    se  <- sd(c(r1$estimate, r2$estimate, r3$estimate))
    
    # 返回 optidml_result 格式
    out <- list(
        estimate = est,
        se = se,
        ci_lower = est - 1.96 * se,
        ci_upper = est + 1.96 * se,
        learner = "ensemble_equal",
        weights = rep(1/3, 3)  # 可选，记录权重
    )
    class(out) <- "optidml_result"
    
    # 如果需要保留组件信息，可附加属性
    attr(out, "components") <- list(r1, r2, r3)
    
    out
}
