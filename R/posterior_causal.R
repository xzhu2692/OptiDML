#' Posterior Causal Distribution
#'
#' Combine bootstrap and Bayesian uncertainty.
#'
#' @param model An `optidml_result` object.
#' @param bootstrap Bootstrap results from `extract_bootstrap_results()`.
#'
#' @return A list containing:
#'   \item{mean}{Mean of the combined distribution.}
#'   \item{sd}{Standard deviation of the combined distribution.}
#'   \item{ci}{95% credible interval.}
#'   \item{distribution}{Combined distribution samples.}
#' @export
#' @importFrom stats rnorm quantile
posterior_causal_distribution <- function(model, bootstrap) {

    combined <- c(
        stats::rnorm(1000, model$estimate, model$se),
        bootstrap$bootstrap_estimates
    )

    list(
        mean = mean(combined),
        sd   = sd(combined),
        ci   = stats::quantile(combined, c(0.025, 0.975)),
        distribution = combined
    )
}
