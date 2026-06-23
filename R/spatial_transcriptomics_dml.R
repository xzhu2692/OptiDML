#' Spatial transcriptomics DML
#'
#' Rank spatial gene-expression features.
#'
#' @param spatial_gene_table Data frame with region, gene, expression.
#'
#' @return Ranked spatial transcriptomic table.
#' @export

spatial_transcriptomics_dml <- function(spatial_gene_table){

    required <- c("region", "gene", "expression")

    if(!all(required %in% names(spatial_gene_table))){
        stop("Input must contain region, gene and expression.")
    }

    out <- stats::aggregate(
        expression ~ region + gene,
        data = spatial_gene_table,
        FUN = mean
    )

    out$Score <- abs(out$expression)

    out <- out[order(out$Score, decreasing = TRUE), ]

    rownames(out) <- NULL

    out
}
