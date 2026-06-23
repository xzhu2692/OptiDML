#' OptiDML logger
#'
#' @param message Message.
#' @param level Log level.
#'
#' @return Invisible message.
#' @export

optidml_log <- function(
    message,
    level = "INFO"
){

    txt <- paste0(
        "[",
        level,
        "] ",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        " - ",
        message
    )

    message(txt)

    invisible(txt)
}
