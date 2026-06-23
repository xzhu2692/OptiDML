#' Create OptiDML error
#'
#' @param message Error message.
#' @param class Error class.
#'
#' @return Error condition.
#' @export

optidml_error <- function(
    message,
    class = "optidml_error"
){

    structure(
        list(
            message = message,
            call = NULL
        ),
        class = c(class, "error", "condition")
    )
}
