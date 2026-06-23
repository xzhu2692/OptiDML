#' Sensitivity report
#'
#' @param data Harmonised data.
#'
#' @return List.
#' @export

sensitivity_report <- function(data){

    beta <- data$beta.outcome /
        data$beta.exposure

    se <- abs(
        data$se.outcome /
        data$beta.exposure
    )

    q <- cochrans_q(
        beta,
        se
    )

    i2 <- i2_statistic(
        q$Q,
        q$df
    )

    egger <- mr_egger_intercept_test(
        data
    )

    score <- sensitivity_confidence_score(
        q$p,
        egger$P
    )

    list(
        cochran_q = q,
        i2 = i2,
        egger = egger,
        confidence_score = score
    )
}
