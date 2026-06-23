#' Deprecation warning
#'
#' @param old Old function.
#' @param new New function.
#'
#' @return Invisible TRUE.
#' @export

deprecate_function <- function(
    old,
    new
){

    warning(
        old,
        " is deprecated. Please use ",
        new,
        " instead.",
        call. = FALSE
    )

    invisible(TRUE)
}
