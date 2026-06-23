#' Instrument quality score
#'
#' @param data Harmonised data.
#'
#' @return Numeric score.
#' @export

instrument_quality_score <- function(data){

    if(!"F_statistic" %in% names(data)){
        data <- calculate_f_statistics(data)
    }

    mean_f <- mean(
        data$F_statistic,
        na.rm = TRUE
    )

    score <- min(
        100,
        mean_f * 2
    )

    score
}
