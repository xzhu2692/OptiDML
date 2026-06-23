#' Validate data dictionary
#'
#' @param data Input data.
#' @param dictionary Data dictionary with column and required.
#'
#' @return TRUE invisibly.
#' @export

validate_data_dictionary <- function(data, dictionary){

    required <- dictionary$column[
        isTRUE(dictionary$required) |
            dictionary$required == TRUE
    ]

    missing <- setdiff(
        required,
        names(data)
    )

    if(length(missing) > 0){
        stop(
            paste(
                "Missing required dictionary columns:",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}
