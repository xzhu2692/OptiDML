#' Instrument Diagnostics
#'
#' Summary statistics for instruments.
#'
#' @param data Harmonised dataset.
#'
#' @return Data frame.
#'
#' @export

iv_diagnostics <- function(data){

    data.frame(

        n_snps = nrow(data),

        mean_F = mean(data$F_statistic),

        median_F = median(data$F_statistic),

        weak_iv_ratio =
            mean(data$F_statistic < 10)

    )

}
