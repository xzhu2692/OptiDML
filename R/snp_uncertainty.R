#' SNP-level Uncertainty Propagation
#'
#' Propagate SNP-level variance into causal effect uncertainty.
#'
#' @param data Harmonised GWAS data (must contain `se.exposure` and `beta.exposure`).
#'
#' @return A list containing:
#'   \item{snp_weighted_estimate}{Weighted causal estimate.}
#'   \item{snp_uncertainty}{Standard error from SNP-level weights.}
#' @export
snp_uncertainty <- function(data) {

    w <- 1 / (data$se.exposure^2 + 1e-8)

    beta_w <- sum(w * data$beta.exposure * data$beta.outcome) /
              sum(w * data$beta.exposure^2)

    se_w <- sqrt(1 / sum(w))

    list(
        snp_weighted_estimate = beta_w,
        snp_uncertainty = se_w
    )
}
