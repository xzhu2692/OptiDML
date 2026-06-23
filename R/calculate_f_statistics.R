#' Calculate F statistics
#'
#' @param data Harmonised data.
#'
#' @return Data frame.
#' @export

calculate_f_statistics <- function(data){

    if(!all(
        c(
            "beta.exposure",
            "se.exposure"
        ) %in% names(data)
    )){
        stop(
            "Missing beta.exposure or se.exposure.",
            call. = FALSE
        )
    }

    data$F_statistic <- (
        data$beta.exposure /
        data$se.exposure
    )^2

    data
}
