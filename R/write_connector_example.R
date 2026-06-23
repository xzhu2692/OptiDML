#' Write connector example
#'
#' @param file Output file.
#'
#' @return File path.
#' @export

write_connector_example <- function(file = "connector_example.R"){

    txt <- c(
        "library(OptiDML)",
        "",
        "opengwas_connector('ieu-a-2')",
        "ieu_metadata_connector(c('ieu-a-2', 'ieu-a-7'))",
        "connector_health_check()"
    )

    writeLines(
        txt,
        file
    )

    file
}
