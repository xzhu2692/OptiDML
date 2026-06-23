#' Cochran Q Test
#'
#' Assess heterogeneity among instrumental variables.
#'
#' @param data Harmonised GWAS data
#'
#' @return List
#' @export

cochran_q <- function(data){

    bx <- data$beta.exposure
    by <- data$beta.outcome
    se <- data$se.outcome

    ratio <- by/bx

    w <- 1/(se^2)

    ivw <- sum(
        w*ratio
    )/sum(w)

    Q <- sum(
        w*(ratio-ivw)^2
    )

    df <- length(ratio)-1

    p <- stats::pchisq(
        Q,
        df,
        lower.tail=FALSE
    )

    list(

        Q=Q,

        df=df,

        p=p

    )

}
