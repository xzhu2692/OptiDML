#' Example exposure and outcome data
#'
#' @param n Number of SNPs.
#'
#' @return List.
#' @export

example_exposure_outcome <- function(n = 100){

    exposure <- data.frame(
        SNP = paste0("rs", seq_len(n)),
        beta.exposure = stats::rnorm(n, 0.1, 0.03),
        se.exposure = stats::runif(n, 0.01, 0.05),
        eaf.exposure = stats::runif(n, 0.05, 0.5),
        pval.exposure = stats::runif(n, 0, 5e-8),
        effect_allele.exposure = sample(c("A", "C", "G", "T"), n, TRUE),
        other_allele.exposure = sample(c("A", "C", "G", "T"), n, TRUE)
    )

    outcome <- data.frame(
        SNP = exposure$SNP,
        beta.outcome = exposure$beta.exposure * 0.3 + stats::rnorm(n, 0, 0.02),
        se.outcome = stats::runif(n, 0.01, 0.05),
        eaf.outcome = exposure$eaf.exposure,
        pval.outcome = stats::runif(n, 0, 1),
        effect_allele.outcome = exposure$effect_allele.exposure,
        other_allele.outcome = exposure$other_allele.exposure
    )

    list(
        exposure = exposure,
        outcome = outcome
    )
}
