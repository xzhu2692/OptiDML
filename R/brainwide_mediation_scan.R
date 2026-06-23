#' Brain-wide mediation scan
#'
#' @param exposure_to_brain Data frame.
#' @param brain_to_outcome Data frame.
#'
#' @return Ranked mediation results.
#' @export

brainwide_mediation_scan <- function(
    exposure_to_brain,
    brain_to_outcome
){

    merged <- merge(
        exposure_to_brain,
        brain_to_outcome,
        by = "Mediator"
    )

    merged$IndirectEffect <-
        merged$BetaXM *
        merged$BetaMY

    merged$AbsEffect <-
        abs(
            merged$IndirectEffect
        )

    merged[
        order(
            -merged$AbsEffect
        ),
    ]
}
