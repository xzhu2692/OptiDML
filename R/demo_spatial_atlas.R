#' Demo spatial causal atlas
#'
#' @return Spatial causal atlas.
#' @export

demo_spatial_atlas <- function(){

    spatial <- data.frame(
        region = rep(c("RegionA", "RegionB", "RegionC"), each = 20),
        Score = abs(stats::rnorm(60))
    )

    region_map <- spatial_causal_mapping(spatial)

    cells <- data.frame(
        cell_type = rep(c("T_cell", "Macrophage"), each = 20),
        neighborhood = rep(c("N1", "N2"), 20),
        score = stats::rnorm(40)
    )

    neigh <- cell_neighborhood_causal(cells)

    spatial_causal_atlas(
        region_map = region_map,
        neighborhood_map = neigh
    )
}
