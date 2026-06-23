#' Read OptiDML manifest
#'
#' @param file Manifest CSV file.
#'
#' @return Manifest table.
#' @export

read_manifest <- function(file){

    x <- utils::read.csv(
        file,
        stringsAsFactors = FALSE
    )

    required <- c(
        "id",
        "type",
        "path"
    )

    missing <- setdiff(
        required,
        names(x)
    )

    if(length(missing) > 0){
        stop(
            paste(
                "Manifest missing columns:",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    x
}
