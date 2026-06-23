#' Spatial multi-omics engine
#'
#' Integrate spatial proteomics, spatial transcriptomics
#' and pathomics.
#'
#' @param spatial_proteomics Spatial proteomics result.
#' @param spatial_transcriptomics Spatial transcriptomics result.
#' @param pathomics Pathomics result.
#'
#' @return Integrated spatial multi-omics table.
#' @export

spatial_multiomics_engine <- function(
    spatial_proteomics = NULL,
    spatial_transcriptomics = NULL,
    pathomics = NULL
){

    pack <- list(
        spatial_proteomics = spatial_proteomics,
        spatial_transcriptomics = spatial_transcriptomics,
        pathomics = pathomics
    )

    out <- lapply(names(pack), function(mod){

        x <- pack[[mod]]

        if(is.null(x)){
            return(NULL)
        }

        x$SpatialModality <- mod
        x
    })

    out <- Filter(Negate(is.null), out)

    if(length(out) == 0){
        return(data.frame())
    }

    do.call(rbind, out)
}
