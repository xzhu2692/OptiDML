#' Spatial mediation atlas
#'
#' @param spatial_results Spatial mediation results.
#'
#' @return Atlas object.
#' @export

spatial_mediation_atlas <- function(
    spatial_results
){

    list(
        regions =
            unique(
                spatial_results$Region
            ),

        top_signals =
            utils::head(
                spatial_results,
                50
            ),

        generated_at =
            Sys.time()
    )
}
