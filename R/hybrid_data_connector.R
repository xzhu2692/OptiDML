#' Hybrid data connector
#'
#' Connect local or remote GWAS metadata.
#'
#' @param source Source type: local_csv, opengwas, ieu.
#' @param id Study ID or file path.
#'
#' @return Connector object or data.
#' @export

hybrid_data_connector <- function(
    source = c("local_csv", "opengwas", "ieu"),
    id
){

    source <- match.arg(source)

    if(source == "local_csv"){
        return(
            read_harmonised_csv(id)
        )
    }

    if(source == "opengwas"){
        return(
            opengwas_connector(id)
        )
    }

    if(source == "ieu"){
        return(
            ieu_metadata_connector(id)
        )
    }
}
