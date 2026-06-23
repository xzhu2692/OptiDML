#' Generate biological hypotheses
#'
#' @param result OptiDML result
#'
#' @return hypotheses
#' @export

hypothesis_generator <- function(result){

    est <- result$model$estimate

    if(est>0){

        return(
            c(
            "Exposure may increase outcome risk",
            "Potential inflammatory pathway involvement"
            )
        )

    }

    c(
        "Exposure may protect against outcome",
        "Potential metabolic regulation pathway"
    )

}
