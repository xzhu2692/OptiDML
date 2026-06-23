#' GWAS Catalog metadata
#'
#' Offline-safe GWAS Catalog metadata wrapper.
#'
#' @param trait Trait keyword.
#'
#' @return Data frame.
#' @export

gwas_catalog_metadata <- function(trait){

    data.frame(
        trait = trait,
        source = "GWAS Catalog",
        status = "metadata_placeholder",
        note = "Use GWAS Catalog REST API or downloaded metadata for production use.",
        stringsAsFactors = FALSE
    )
}
