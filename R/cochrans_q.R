#' Cochran's Q statistic
#'
#' @param beta SNP-specific estimates.
#' @param se Standard errors.
#'
#' @return List.
#' @export

cochrans_q <- function(beta, se){

    w <- 1 / se^2

    beta_ivw <- sum(
        w * beta
    ) / sum(w)

    Q <- sum(
        w * (beta - beta_ivw)^2
    )

    p <- stats::pchisq(
        Q,
        df = length(beta) - 1,
        lower.tail = FALSE
    )

    list(
        Q = Q,
        df = length(beta) - 1,
        p = p
    )
}
