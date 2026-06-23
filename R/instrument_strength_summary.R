#' Instrument strength summary
#'
#' @param data Harmonised data.
#'
#' @return Summary table.
#' @export

instrument_strength_summary <- function(data){

    if(!"F_statistic" %in% names(data)){
        data <- calculate_f_statistics(data)
    }

    data.frame(
        N_IV = nrow(data),
        Mean_F = mean(data$F_statistic, na.rm = TRUE),
        Median_F = median(data$F_statistic, na.rm = TRUE),
        Min_F = min(data$F_statistic, na.rm = TRUE),
        Max_F = max(data$F_statistic, na.rm = TRUE)
    )
}
