#' Standardize OptiDML column names
#'
#' @param data Input data.
#'
#' @return Data with standardized names.
#' @export

standardize_columns <- function(data){

    names(data) <- gsub(
        "-",
        ".",
        names(data)
    )

    names(data) <- gsub(
        "_",
        ".",
        names(data)
    )

    data
}
