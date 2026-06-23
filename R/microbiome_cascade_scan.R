#' Microbiome cascade scan
#'
#' @param microbiome_to_metabolite Data frame.
#' @param metabolite_to_disease Data frame.
#'
#' @return Ranked pathways.
#' @export

microbiome_cascade_scan <- function(
    microbiome_to_metabolite,
    metabolite_to_disease
){

    merged <- merge(
        microbiome_to_metabolite,
        metabolite_to_disease,
        by = "Mediator"
    )

    merged$CascadeEffect <-
        merged$BetaMM *
        merged$BetaMD

    merged[
        order(
            -abs(merged$CascadeEffect)
        ),
    ]
}
