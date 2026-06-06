#' Extract DML Results
#'
#' @param result Output from run_dml()
#'
#' @return Result table
#' @export

extract_results <- function(result){

    model <- result$model

    data.frame(

        Estimate =
            model$coef,

        SE =
            model$se,

        P.value =
            model$pval,

        CI.lower =
            model$confint()[1],

        CI.upper =
            model$confint()[2]

    )

}