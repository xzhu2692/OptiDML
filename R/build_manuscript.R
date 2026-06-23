#' Auto manuscript generator
#'
#' Create Nature-style manuscript draft
#'
#' @param result OptiDML result
#'
#' @return character
#' @export

build_manuscript <- function(result){

    txt <- paste0(

        "# Title\n\n",

        "Machine-learning based causal inference using OptiDML\n\n",

        "# Abstract\n\n",

        "OptiDML identified a causal effect of ",

        round(
            result$model$estimate,
            4
        ),

        ".\n\n",

        "# Results\n\n",

        "The estimated causal effect was ",

        round(
            result$model$estimate,
            4
        ),

        "."

    )

    txt

}
