#' Bayesian network MR
#'
#' @param edges Edge table with from, to and estimate.
#' @param prior_sd Prior standard deviation.
#'
#' @return Edge posterior table.
#' @export

bayesian_network_mr <- function(
    edges,
    prior_sd = 10
){

    required <- c("from", "to", "estimate", "se")

    if(!all(required %in% names(edges))){
        stop("edges must contain from, to, estimate and se.")
    }

    post_var <- 1 / (
        1 / edges$se^2 +
        1 / prior_sd^2
    )

    post_mean <- post_var * (
        edges$estimate / edges$se^2
    )

    data.frame(
        from = edges$from,
        to = edges$to,
        posterior_mean = post_mean,
        posterior_sd = sqrt(post_var),
        posterior_lower = post_mean - 1.96 * sqrt(post_var),
        posterior_upper = post_mean + 1.96 * sqrt(post_var)
    )
}
