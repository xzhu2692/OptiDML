#' Experimental API functions
#'
#' @return Character vector.
#' @export

experimental_api <- function(){

    all <- ls("package:OptiDML")

    setdiff(
        all,
        stable_api()
    )
}
