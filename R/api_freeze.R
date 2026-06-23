#' Freeze stable API
#'
#' @param version Version label.
#'
#' @return API freeze table.
#' @export

api_freeze <- function(version = "1.0.0"){

    api <- function_registry()

    api$Version <- version
    api$Frozen <- TRUE

    api
}
