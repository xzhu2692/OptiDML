#' Benchmark validation engine
#'
#' @param n_sim Number of simulations.
#' @param true_effect True simulated causal effect.
#'
#' @return Data frame.
#' @export

benchmark_validation <- function(n_sim = 100, true_effect = 0.3){

    out <- vector("list", n_sim)

    for(i in seq_len(n_sim)){

        dat <- simulate_mr_data(
            n = 100,
            beta = true_effect
        )

        fit <- run_dml(dat)

        out[[i]] <- data.frame(
            Simulation = i,
            True = true_effect,
            Estimate = fit$estimate,
            SE = fit$se,
            Bias = fit$estimate - true_effect
        )
    }

    do.call(rbind, out)
}
