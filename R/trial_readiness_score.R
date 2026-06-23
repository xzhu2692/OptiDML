#' Clinical trial readiness score
#'
#' Score therapeutic candidates for trial prioritization.
#'
#' @param repurposing_table Ranked repurposing table.
#'
#' @return Trial readiness table.
#' @export

trial_readiness_score <- function(repurposing_table){

    required <- c(
        "drug",
        "RepurposingScore",
        "DirectionConsistent"
    )

    if(!all(required %in% names(repurposing_table))){
        stop("Input must contain drug, RepurposingScore and DirectionConsistent.")
    }

    x <- repurposing_table

    x$CausalEvidence <- scale(
        x$RepurposingScore
    )[,1]

    x$DirectionEvidence <- ifelse(
        x$DirectionConsistent,
        1,
        -1
    )

    x$TrialReadinessScore <- x$CausalEvidence +
        x$DirectionEvidence

    x <- x[
        order(
            x$TrialReadinessScore,
            decreasing = TRUE
        ),
    ]

    rownames(x) <- NULL

    x
}
