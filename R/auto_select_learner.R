#' Automatically Select Best Learner
#'
#' Based on data characteristics (sample size, number of features, etc.)
#' select the most suitable learner for Double Machine Learning.
#'
#' @param data Harmonised GWAS dataset (data frame with required columns).
#'
#' @return A character string specifying the selected learner:
#'   \itemize{
#'     \item \code{"ranger"} for small sample sizes,
#'     \item \code{"glmnet"} for high-dimensional data,
#'     \item \code{"ensemble"} for normal cases.
#'   }
#' @export
auto_select_learner <- function(data) {
    # 实现细节（示例）
    n <- nrow(data)
    p <- ncol(data)  # 或使用特征数量

    if (n < 100) {
        return("ranger")
    } else if (p > 50) {
        return("glmnet")
    } else {
        return("ensemble")
    }
}
