#' Pathway priority score
#'
#' @param network_posterior Output from bayesian_network_mr().
#'
#' @return Scored edge table.
#' @export

pathway_priority_score <- function(network_posterior){

    x <- network_posterior

    x$PriorityScore <- abs(x$posterior_mean) /
        pmax(x$posterior_sd, 1e-8)

    x[order(-x$PriorityScore), ]
}
