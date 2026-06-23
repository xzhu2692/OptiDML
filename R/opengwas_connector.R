#' OpenGWAS connector
#'
#' Create OpenGWAS query metadata.
#'
#' @param id OpenGWAS study ID.
#'
#' @return OpenGWAS query object.
#' @export

opengwas_connector <- function(id){

    if(missing(id) || length(id) == 0){
        stop("OpenGWAS id is required.", call. = FALSE)
    }

    list(
        source = "OpenGWAS",
        id = id,
        endpoint = paste0(
            "https://gwas-api.mrcieu.ac.uk/",
            "gwasinfo/",
            id
        ),
        generated_at = Sys.time()
    )
}
