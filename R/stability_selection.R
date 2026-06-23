#' Stability Selection for OptiDML
#'
#' Evaluate robustness of DML estimates
#' across repeated subsampling.
#'
#' @param data Harmonised data
#' @param n_iter Number of iterations
#' @param prop Sampling proportion
#'
#' @return Data frame
#' @export

stability_selection <- function(
        data,
        n_iter=100,
        prop=0.8
){

    estimates <- numeric(n_iter)

    n <- nrow(data)

    for(i in seq_len(n_iter)){

        idx <- sample(
            seq_len(n),
            size=floor(prop*n),
            replace=FALSE
        )

        fit <- run_dml(
            data[idx,]
        )

        estimates[i] <- fit$estimate

    }

    data.frame(

        Mean=mean(estimates),

        SD=sd(estimates),

        Lower=quantile(
            estimates,
            .025
        ),

        Upper=quantile(
            estimates,
            .975
        )

    )

}
