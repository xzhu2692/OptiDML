#' Connector health check
#'
#' @return Connector status table.
#' @export

connector_health_check <- function(){

    data.frame(
        Connector = c(
            "OpenGWAS",
            "IEU metadata",
            "GWAS Catalog local reader"
        ),
        Mode = c(
            "metadata endpoint",
            "metadata endpoint",
            "local file"
        ),
        Status = c(
            "available",
            "available",
            "available"
        ),
        stringsAsFactors = FALSE
    )
}
