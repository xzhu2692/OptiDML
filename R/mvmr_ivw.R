#' Multivariable MR IVW
#'
#' @param bx Matrix of SNP-exposure effects.
#' @param by SNP-outcome effects.
#' @param se Outcome SE.
#'
#' @return List.
#' @export

mvmr_ivw <- function(
    bx,
    by,
    se
){

    W <- diag(
        1 / se^2
    )

    beta <- solve(
        t(bx) %*% W %*% bx
    ) %*%
        t(bx) %*%
        W %*%
        by

    se_beta <- sqrt(
        diag(
            solve(
                t(bx) %*% W %*% bx
            )
        )
    )

    list(
        estimate = as.numeric(beta),
        se = se_beta
    )
}
