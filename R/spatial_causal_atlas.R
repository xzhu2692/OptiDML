#' Spatial causal atlas
#'
#' Integrate region and cell-neighborhood causal maps.
#'
#' @param region_map Region-level causal map.
#' @param neighborhood_map Cell-neighborhood causal map.
#'
#' @return List containing atlas layers.
#' @export

spatial_causal_atlas <- function(
    region_map = NULL,
    neighborhood_map = NULL
){

    list(
        region_layer = region_map,
        neighborhood_layer = neighborhood_map,
        generated_at = Sys.time()
    )
}
