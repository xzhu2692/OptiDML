#' Direction consistency
#'
#' Evaluate whether drug action direction matches causal evidence.
#'
#' @param mapped_table Drug-target mapped table.
#'
#' @return Table with direction consistency.
#' @export

direction_consistency <- function(mapped_table){

    required <- c("estimate", "action")

    if(!all(required %in% names(mapped_table))){
        stop("Input must contain estimate and action columns.")
    }

    x <- mapped_table

    x$DirectionConsistent <- with(
        x,
        ifelse(
            estimate > 0 & action %in% c("inhibitor", "antagonist"),
            TRUE,
            ifelse(
                estimate < 0 & action %in% c("agonist", "activator"),
                TRUE,
                FALSE
            )
        )
    )

    x
}
