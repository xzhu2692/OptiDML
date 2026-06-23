#' Target prioritization
#'
#' Prioritize therapeutic targets using causal and pathway evidence.
#'
#' @param target_table Target table with target, estimate and p.
#' @param pathway_table Optional pathway enrichment table.
#'
#' @return Prioritized targets.
#' @export

target_prioritization <- function(
    target_table,
    pathway_table = NULL
){

    ranked <- druggability_score(
        target_table
    )

    ranked$PathwaySupport <- 0

    if(!is.null(pathway_table) && "Overlap" %in% names(pathway_table)){

        ranked$PathwaySupport <- mean(
            pathway_table$Overlap,
            na.rm = TRUE
        )
    }

    ranked$PriorityScore <- ranked$DruggabilityScore +
        ranked$PathwaySupport

    ranked <- ranked[
        order(
            ranked$PriorityScore,
            decreasing = TRUE
        ),
    ]

    rownames(ranked) <- NULL

    ranked
}
