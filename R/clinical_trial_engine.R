#' Clinical trial prioritization engine
#'
#' @param repurposing_object Output from therapeutic_repurposing_engine().
#' @param feasibility_database Optional feasibility database.
#'
#' @return Clinical trial prioritization object.
#' @export

clinical_trial_engine <- function(
    repurposing_object,
    feasibility_database = NULL
){

    trial <- trial_readiness_score(
        repurposing_object$ranked
    )

    translated <- translational_feasibility(
        trial,
        feasibility_database = feasibility_database
    )

    list(
        trial_readiness = trial,
        translational_priority = translated,
        generated_at = Sys.time()
    )
}
