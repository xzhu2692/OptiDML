#' Clinical decision support report
#'
#' @param result OptiDML result.
#'
#' @return Character.
#' @export

clinical_decision_support <- function(result){

    est <- result$model$estimate

    direction <- ifelse(
        est > 0,
        "risk-increasing",
        "risk-reducing"
    )

    paste0(
        "Clinical translation summary:\n",
        "The estimated causal effect is ",
        direction,
        ". This result should not be interpreted as direct clinical guidance, ",
        "but it may help prioritize downstream validation, mechanistic studies, ",
        "and translational follow-up."
    )
}
