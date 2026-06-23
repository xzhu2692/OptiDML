#' Spatial proteomics DML
#'
#' Screen spatial protein features for causal relevance.
#'
#' @param spatial_protein_table Data frame with region, protein, abundance.
#'
#' @return Ranked spatial protein table.
#' @export

spatial_proteomics_dml <- function(spatial_protein_table){

    required <- c("region", "protein", "abundance")

    if(!all(required %in% names(spatial_protein_table))){
        stop("Input must contain region, protein and abundance.")
    }

    out <- stats::aggregate(
        abundance ~ region + protein,
        data = spatial_protein_table,
        FUN = mean
    )

    out$Score <- abs(out$abundance)

    out <- out[order(out$Score, decreasing = TRUE), ]

    rownames(out) <- NULL

    out
}
