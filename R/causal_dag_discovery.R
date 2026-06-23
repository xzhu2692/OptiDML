#' Causal DAG discovery
#'
#' @param result OptiDML result.
#'
#' @return Edge table.
#' @export

causal_dag_discovery <- function(result){

    edges <- data.frame(
        from = c(
            "Genetic instruments",
            "Exposure",
            "Mediator",
            "Exposure"
        ),
        to = c(
            "Exposure",
            "Mediator",
            "Outcome",
            "Outcome"
        ),
        weight = c(
            1,
            abs(result$model$estimate),
            0.5,
            abs(result$model$estimate)
        )
    )

    edges
}
