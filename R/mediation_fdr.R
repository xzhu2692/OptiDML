#' FDR correction for mediation scan
#'
#' @param data Mediation result table.
#' @param p_column P-value column.
#'
#' @return Data frame.
#' @export

mediation_fdr <- function(
    data,
    p_column = "P"
){

    data$FDR <- stats::p.adjust(
        data[[p_column]],
        method = "BH"
    )

    data
}
