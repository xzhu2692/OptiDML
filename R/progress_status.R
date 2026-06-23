#' Progress status
#'
#' @param current Current step.
#' @param total Total steps.
#'
#' @return Character.
#' @export

progress_status <- function(current, total){

    pct <- round(
        100 * current / total,
        1
    )

    msg <- paste0(
        current,
        "/",
        total,
        " (",
        pct,
        "%)"
    )

    message(msg)

    invisible(msg)
}
