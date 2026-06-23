#' Clinical translation report
#'
#' @param result result
#'
#' @export

clinical_report <- function(result){

    paste0(

        "Estimated causal effect: ",

        round(
            result$model$estimate,
            4
        ),

        "\nClinical interpretation required."

    )

}
