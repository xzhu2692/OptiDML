#' Validate OptiDML result
#'
#' @param result OptiDML result.
#'
#' @return TRUE invisibly.
#' @export

validate_result <- function(result){

    required <- c(
        "model",
        "results"
    )

    missing <- setdiff(
        required,
        names(result)
    )

    if(length(missing) > 0){
        stop(
            paste(
                "Missing result fields:",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}
