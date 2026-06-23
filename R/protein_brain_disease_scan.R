#' Protein-Brain-Disease cascade scan
#'
#' @param protein_to_brain Data frame.
#' @param brain_to_disease Data frame.
#'
#' @return Ranked cascades.
#' @export

protein_brain_disease_scan <- function(
    protein_to_brain,
    brain_to_disease
){

    merged <- merge(
        protein_to_brain,
        brain_to_disease,
        by = "Mediator"
    )

    merged$CascadeEffect <-
        merged$BetaPB *
        merged$BetaBD

    merged[
        order(
            -abs(merged$CascadeEffect)
        ),
    ]
}
