#' Effective instrument count
#'
#' @param data Harmonised data.
#'
#' @return Numeric.
#' @export

effective_instrument_count <- function(data){

    if(!"F_statistic" %in% names(data)){
        data <- calculate_f_statistics(data)
    }

    sum(
        data$F_statistic >= 10,
        na.rm = TRUE
    )
}
