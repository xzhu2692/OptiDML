#' Adaptive ensemble weighting
#'
#' @param models list of fitted models
#'
#' @return weighted estimate
#' @export

adaptive_ensemble <- function(models){

    se <- sapply(
        models,
        function(x)x$se
    )

    w <- 1/se^2

    w <- w/sum(w)

    est <- sum(

        sapply(
            models,
            function(x)x$estimate
        )*w
    )

    list(

        estimate=est,

        weights=w
    )

}
