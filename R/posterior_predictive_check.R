#' Posterior predictive check
#'
#' @param model model object
#'
#' @return predictive diagnostics
#' @export

posterior_predictive_check <- function(

    model

){

    pred <- rnorm(

        1000,

        model$estimate,

        model$se

    )

    list(

        mean=

        mean(pred),

        sd=

        sd(pred),

        lower=

        quantile(
            pred,
            .025
        ),

        upper=

        quantile(
            pred,
            .975
        )

    )

}
