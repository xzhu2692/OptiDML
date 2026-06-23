#' Metabolome-wide mediation scan
#'
#' @param exposure_to_metabolite Data frame.
#' @param metabolite_to_outcome Data frame.
#'
#' @return Ranked metabolites.
#' @export

metabolomewide_mediation_scan <- function(
    exposure_to_metabolite,
    metabolite_to_outcome
){

    brainwide_mediation_scan(
        exposure_to_metabolite,
        metabolite_to_outcome
    )
}
