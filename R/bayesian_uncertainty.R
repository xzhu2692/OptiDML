#' Bayesian posterior inference
#'
#' Approximate posterior causal distribution.
#'
#' @param model OptiDML model.
#' @param n_draws Posterior draws.
#' @param prior_mean Prior mean.
#' @param prior_sd Prior SD.
#'
#' @return List.
#' @export

bayesian_uncertainty <- function(
    model,
    n_draws = 5000,
    prior_mean = 0,
    prior_sd = 10
){

    beta <- model$estimate
    se <- model$se

    post_var <- 1 / (1 / se^2 + 1 / prior_sd^2)

    post_mean <- post_var * (
        beta / se^2 +
        prior_mean / prior_sd^2
    )

    draws <- stats::rnorm(
        n_draws,
        mean = post_mean,
        sd = sqrt(post_var)
    )

    list(
        posterior_mean = mean(draws),
        posterior_sd = stats::sd(draws),
        credible_interval = stats::quantile(draws, c(0.025, 0.975)),
        posterior_probability_positive = mean(draws > 0),
        draws = draws
    )
}
