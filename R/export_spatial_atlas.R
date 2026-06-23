#' Export spatial causal atlas
#'
#' @param atlas Spatial causal atlas object.
#' @param dir Output directory.
#'
#' @return Directory path.
#' @export

export_spatial_atlas <- function(atlas, dir = "spatial_causal_atlas"){

    dir.create(dir, showWarnings = FALSE, recursive = TRUE)

    if(!is.null(atlas$region_layer)){
        utils::write.csv(
            atlas$region_layer,
            file.path(dir, "region_layer.csv"),
            row.names = FALSE
        )
    }

    if(!is.null(atlas$neighborhood_layer)){
        utils::write.csv(
            atlas$neighborhood_layer,
            file.path(dir, "neighborhood_layer.csv"),
            row.names = FALSE
        )
    }

    saveRDS(
        atlas,
        file.path(dir, "spatial_causal_atlas.rds")
    )

    dir
}
