#' Mediation effect
#'
#' @param beta_xm Exposure -> mediator
#' @param beta_my Mediator -> outcome
#' @param beta_xy Total effect
#'
#' @return List.
#' @export

mediation_effect <- function(
    beta_xm,
    beta_my,
    beta_xy
){

    indirect <- beta_xm * beta_my

    direct <- beta_xy - indirect

    prop <- indirect / beta_xy

    list(
        indirect = indirect,
        direct = direct,
        proportion = prop
    )
}
