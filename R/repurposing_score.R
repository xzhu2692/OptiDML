#' Drug repurposing score
#'
#' Score drugs using causal evidence and direction consistency.
#'
#' @param mapped_table Drug-target mapped table.
#'
#' @return Ranked drug repurposing table.
#' @export

repurposing_score <- function(mapped_table){

    required <- c("drug", "estimate", "p", "DirectionConsistent")

    if(!all(required %in% names(mapped_table))){
        stop("Input must contain drug, estimate, p and DirectionConsistent.")
    }

    x <- mapped_table

    x$EvidenceScore <- -log10(
        pmax(x$p, 1e-300)
    )

    x$EffectScore <- abs(
        x$estimate
    )

    x$DirectionScore <- ifelse(
        x$DirectionConsistent,
        1,
        -1
    )

    x$RepurposingScore <- scale(x$EvidenceScore)[,1] +
        scale(x$EffectScore)[,1] +
        x$DirectionScore

    x <- x[
        order(
            x$RepurposingScore,
            decreasing = TRUE
        ),
    ]

    rownames(x) <- NULL

    x
}
