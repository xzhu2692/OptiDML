#' Set OptiDML seed
#'
#' @param seed Random seed.
#'
#' @return Seed.
#' @export

set_optidml_seed <- function(seed = 123){

    set.seed(seed)

    invisible(seed)
}
