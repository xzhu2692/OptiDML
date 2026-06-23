#' Mediation summary
#'
#' @param fit Output from mediation_effect().
#' @param mediator_name Mediator name.
#'
#' @return Data frame.
#' @export

mediation_summary <- function(
    fit,
    mediator_name = "Mediator"
){

    data.frame(
        Mediator = mediator_name,
        IndirectEffect = fit$indirect,
        DirectEffect = fit$direct,
        MediatedProportion = fit$proportion
    )
}
