#' IEU metadata connector
#'
#' Build IEU metadata table from study IDs.
#'
#' @param ids Character vector of IEU study IDs.
#'
#' @return Metadata table.
#' @export

ieu_metadata_connector <- function(ids){

    data.frame(
        id = ids,
        source = "IEU OpenGWAS",
        endpoint = paste0(
            "https://gwas-api.mrcieu.ac.uk/gwasinfo/",
            ids
        ),
        stringsAsFactors = FALSE
    )
}
