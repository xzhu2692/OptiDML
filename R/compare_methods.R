#' Compare Methods
#'
#' Compare OLS, WLS and OptiDML.
#'
#' @param data Harmonised GWAS data.
#'
#' @return Data frame of method comparison.
#' @export

compare_methods <- function(data) {

    ols <- stats::lm(beta.outcome ~ beta.exposure, data = data)

    w <- 1 / pmax(data$se.outcome^2, 5e-8)
    wls <- stats::lm(beta.outcome ~ beta.exposure, data = data, weights = w)

    dml <- run_dml(data)

    data.frame(
        Method = c("OLS", "WLS", "DML"),
        Estimate = c(
            stats::coef(ols)[2],
            stats::coef(wls)[2],
            dml$estimate
        )
    )
}
