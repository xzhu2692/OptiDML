#' Multi-step mediation effect
#'
#' @param effects Numeric vector of path effects.
#'
#' @return Indirect effect.
#' @export

multistep_mediation <- function(effects){

    prod(
        effects,
        na.rm = TRUE
    )
}
