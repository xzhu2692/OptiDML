#' OpenGWAS metadata placeholder
#'
#' Retrieve or define metadata for OpenGWAS ID.
#'
#' @param id OpenGWAS ID.
#' @param query_online Logical.
#'
#' @return Data frame.
#' @export

opengwas_metadata <- function(
    id,
    query_online = FALSE
){

    if(!query_online){

        return(
            data.frame(
                id = id,
                source = "OpenGWAS",
                status = "offline_placeholder",
                stringsAsFactors = FALSE
            )
        )
    }

    url <- opengwas_query_url(
        endpoint = "gwasinfo",
        id = id
    )

    txt <- tryCatch(
        readLines(url, warn = FALSE),
        error = function(e) NULL
    )

    if(is.null(txt)){
        return(
            data.frame(
                id = id,
                source = "OpenGWAS",
                status = "query_failed",
                stringsAsFactors = FALSE
            )
        )
    }

    data.frame(
        id = id,
        source = "OpenGWAS",
        status = "retrieved",
        raw = paste(txt, collapse = ""),
        stringsAsFactors = FALSE
    )
}
