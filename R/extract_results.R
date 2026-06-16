#' Extract DML Results
#'
#' @param result Output from run_dml()
#'
#' @return Result table
#' @export

extract_results <- function(result){

    model <- result$model

    ci <- model$confint()

data.frame(
    Estimate = model$coef,
    SE       = model$se,
    P.value  = model$pval,
    CI.lower = ci[1,1],
    CI.upper = ci[1,2]
)

}
