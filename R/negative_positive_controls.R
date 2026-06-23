#' Negative and positive control analysis
#'
#' @param data Harmonised data.
#' @param true_effect Expected positive-control effect.
#'
#' @return Data frame.
#' @export

control_analysis <- function(data, true_effect = 0.3){

    pos <- simulate_mr_data(
        n = nrow(data),
        beta = true_effect
    )

    neg <- simulate_mr_data(
        n = nrow(data),
        beta = 0
    )

    pos_fit <- run_dml(pos)
    neg_fit <- run_dml(neg)

    data.frame(
        Control = c("Positive", "Negative"),
        Estimate = c(pos_fit$estimate, neg_fit$estimate),
        SE = c(pos_fit$se, neg_fit$se),
        Expected = c(true_effect, 0)
    )
}
