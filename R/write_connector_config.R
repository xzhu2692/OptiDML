#' Write connector config
#'
#' @param file Output config file.
#'
#' @return File path.
#' @export

write_connector_config <- function(
    file = "connectors.yml"
){

    txt <- paste0(
        "opengwas:\n",
        "  api: https://api.opengwas.io/api\n",
        "  mode: offline-safe\n",
        "gwas_catalog:\n",
        "  api: https://www.ebi.ac.uk/gwas/rest/api\n",
        "  mode: offline-safe\n"
    )

    writeLines(
        txt,
        file
    )

    file
}
