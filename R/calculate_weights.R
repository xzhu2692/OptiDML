#' Calculate SNP Weights
#'
#' @param data Harmonised data
#'
#' @return data with weights
#' @export

calculate_weights <- function(data){

    w <- data$F_statistic

    w / mean(w)

}
