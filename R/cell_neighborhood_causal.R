#' Cell-neighborhood causal analysis
#'
#' Estimate causal scores across cell neighborhoods.
#'
#' @param cell_table Data frame with cell_type, neighborhood, score.
#'
#' @return Ranked neighborhood table.
#' @export

cell_neighborhood_causal <- function(cell_table){

    required <- c("cell_type", "neighborhood", "score")

    if(!all(required %in% names(cell_table))){
        stop("Input must contain cell_type, neighborhood and score.")
    }

    out <- stats::aggregate(
        score ~ cell_type + neighborhood,
        data = cell_table,
        FUN = mean
    )

    names(out)[3] <- "CausalScore"

    out <- out[order(out$CausalScore, decreasing = TRUE), ]

    rownames(out) <- NULL

    out
}
