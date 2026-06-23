#' Proteome-wide mediation scan
#'
#' @param exposure_to_protein Data frame.
#' @param protein_to_outcome Data frame.
#'
#' @return Ranked proteins.
#' @export

proteomewide_mediation_scan <- function(
    exposure_to_protein,
    protein_to_outcome
){

    brainwide_mediation_scan(
        exposure_to_protein,
        protein_to_outcome
    )
}
