#' Mediation atlas
#'
#' @param mediation_results Mediation scan results.
#'
#' @return Summary.
#' @export

mediation_atlas <- function(
    mediation_results
){

    list(
        top_hits =
            utils::head(
                mediation_results,
                50
            ),

        n_significant =
            sum(
                mediation_results$FDR < 0.05,
                na.rm = TRUE
            ),

        generated_at =
            Sys.time()
    )
}
