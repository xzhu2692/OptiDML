#' Data ingestion report
#'
#' @param manifest Manifest table.
#'
#' @return Data frame.
#' @export

data_ingestion_report <- function(manifest){

    data.frame(
        Files = nrow(manifest),
        Types = paste(unique(manifest$type), collapse = ", "),
        MissingPaths = sum(!file.exists(manifest$path))
    )
}
