#' Extract Bootstrap Results
#'
#' Summarise bootstrap estimates
#'
#' @param x Bootstrap estimates
#'
#' @return Data frame
#'
#' @export

extract_bootstrap_results <- function(x) {

    x <- x[is.finite(x)]

    data.frame(
        Estimate = mean(x),
        SE = sd(x),
        CI.lower = quantile(x, 0.025),
        CI.upper = quantile(x, 0.975),
        N = length(x)
    )
}
