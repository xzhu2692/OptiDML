#' I2 heterogeneity statistic
#'
#' @param Q Cochran Q.
#' @param df Degrees of freedom.
#'
#' @return I2 value.
#' @export

i2_statistic <- function(Q, df){

    max(
        0,
        (Q - df) / Q
    ) * 100
}
