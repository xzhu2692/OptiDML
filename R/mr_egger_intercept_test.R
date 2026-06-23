#' MR-Egger intercept test
#'
#' @param data Harmonised data.
#'
#' @return Data frame.
#' @export

mr_egger_intercept_test <- function(data){

    fit <- stats::lm(
        beta.outcome ~ beta.exposure,
        data = data
    )

    s <- summary(fit)

    data.frame(
        Intercept =
            coef(fit)[1],

        SE =
            s$coefficients[1,2],

        P =
            s$coefficients[1,4]
    )
}
