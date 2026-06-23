#' Therapeutic repurposing engine
#'
#' @param target_table Target table with target, estimate and p.
#' @param drug_database Drug database with drug, target and action.
#'
#' @return Therapeutic repurposing object.
#' @export

therapeutic_repurposing_engine <- function(
    target_table,
    drug_database
){

    mapped <- drug_target_mapping(
        target_table,
        drug_database
    )

    directed <- direction_consistency(
        mapped
    )

    ranked <- repurposing_score(
        directed
    )

    list(
        mapped = mapped,
        directed = directed,
        ranked = ranked,
        generated_at = Sys.time()
    )
}
