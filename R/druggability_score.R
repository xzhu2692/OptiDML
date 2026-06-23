#' Druggability score
#'
#' Score candidate targets by causal evidence and prior druggability.
#'
#' @param target_table Data frame with target, estimate, p.
#'
#' @return Scored target table.
#' @export

druggability_score <- function(target_table){

    required <- c("target", "estimate", "p")

    if(!all(required %in% names(target_table))){
        stop("Input must contain target, estimate and p.")
    }

    x <- target_table

    x$EvidenceScore <- -log10(
        pmax(x$p, 1e-300)
    )

    x$EffectScore <- abs(
        x$estimate
    )

    x$DruggabilityScore <- scale(
        x$EvidenceScore
    )[,1] +
        scale(
            x$EffectScore
        )[,1]

    x <- x[
        order(
            x$DruggabilityScore,
            decreasing = TRUE
        ),
    ]

    rownames(x) <- NULL

    x
}
