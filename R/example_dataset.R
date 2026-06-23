#' Example harmonised dataset
#'
#' @param n Number of SNPs.
#'
#' @return Example data frame.
#' @export

example_harmonised_data <- function(n = 100){

    data.frame(
        SNP = paste0("rs", seq_len(n)),
        beta.exposure = stats::rnorm(n, 0.1, 0.03),
        beta.outcome = stats::rnorm(n, 0.05, 0.03),
        se.exposure = stats::runif(n, 0.01, 0.05),
        se.outcome = stats::runif(n, 0.01, 0.05),
        af.exposure = stats::runif(n, 0.05, 0.5),
        F_statistic = stats::runif(n, 10, 40)
    )
}
