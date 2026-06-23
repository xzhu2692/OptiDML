#' OpenGWAS query URL
#'
#' Build OpenGWAS API URL.
#'
#' @param endpoint API endpoint.
#' @param id Optional GWAS ID.
#'
#' @return URL string.
#' @export

opengwas_query_url <- function(
    endpoint = "gwasinfo",
    id = NULL
){

    base <- "https://api.opengwas.io/api"

    if(is.null(id)){
        return(
            paste0(base, "/", endpoint)
        )
    }

    paste0(
        base,
        "/",
        endpoint,
        "/",
        id
    )
}
