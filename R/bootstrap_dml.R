#' Bootstrap DML
#'
#' Bootstrap confidence interval
#'
#' @param data Harmonised GWAS data
#' @param n_boot Number of bootstrap iterations
#'
#' @return Numeric vector of bootstrap estimates
#'
#' @export

bootstrap_dml <- function(data, n_boot = 100) {

    estimates <- numeric(n_boot)

    for (i in seq_len(n_boot)) {

        idx <- sample(nrow(data), replace = TRUE)
        boot_data <- data[idx, ]

        fit <- run_dml(boot_data, n_folds = 3)

        estimates[i] <- fit$coef[1]
    }

    estimates
}
