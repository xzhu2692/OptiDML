#' Weak IV diagnostic
#'
#' @param data Harmonised data.
#' @param threshold F-statistic threshold.
#'
#' @return Diagnostic table.
#' @export

weak_iv_diagnostic <- function(
    data,
    threshold = 10
){

    if(!"F_statistic" %in% names(data)){
        data <- calculate_f_statistics(data)
    }

    weak <- data$F_statistic < threshold

    data.frame(
        Total_IVs = nrow(data),
        Weak_IVs = sum(weak),
        Strong_IVs = sum(!weak),
        Weak_IV_Rate = mean(weak)
    )
}
