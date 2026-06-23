#' Screen candidate mediators
#'
#' @param exposure_effects Exposure->Mediator
#' @param mediator_effects Mediator->Outcome
#'
#' @return Ranked mediators.
#' @export

screen_mediators <- function(
    exposure_effects,
    mediator_effects
){

    res <- merge(
        exposure_effects,
        mediator_effects,
        by = "Mediator"
    )

    res$IndirectEffect <-
        res$BetaXM *
        res$BetaMY

    res[
        order(
            -abs(
                res$IndirectEffect
            )
        ),
    ]
}
