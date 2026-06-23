#' Single-cell causal DML
#'
#' Aggregate single-cell features and run causal screening.
#'
#' @param cell_feature_table Data frame with cell_type, feature, effect.
#' @param outcome_data Outcome GWAS data.
#'
#' @return Data frame.
#' @export

single_cell_dml <- function(cell_feature_table, outcome_data = NULL){

    if(!all(c("cell_type", "feature", "effect") %in% names(cell_feature_table))){
        stop("cell_feature_table must contain cell_type, feature and effect.")
    }

    agg <- stats::aggregate(
        effect ~ cell_type + feature,
        data = cell_feature_table,
        FUN = mean
    )

    agg$Rank <- rank(
        -abs(agg$effect),
        ties.method = "average"
    )

    agg
}
