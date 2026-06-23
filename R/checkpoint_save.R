#' Save checkpoint
#'
#' @param object Object.
#' @param file File path.
#'
#' @return File path.
#' @export

checkpoint_save <- function(
    object,
    file
){

    saveRDS(
        object,
        file
    )

    file
}
