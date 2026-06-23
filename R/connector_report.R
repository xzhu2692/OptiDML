#' Connector report
#'
#' Summarise external GWAS connector configuration.
#'
#' @param ids GWAS IDs.
#' @param traits Trait keywords.
#'
#' @return Data frame.
#' @export

connector_report <- function(
    ids = NULL,
    traits = NULL
){

    a <- NULL
    b <- NULL

    if(!is.null(ids)){
        a <- do.call(
            rbind,
            lapply(ids, opengwas_metadata)
        )
    }

    if(!is.null(traits)){
        b <- do.call(
            rbind,
            lapply(traits, gwas_catalog_metadata)
        )
    }

    out <- list(
        opengwas = a,
        gwas_catalog = b
    )

    out
}
