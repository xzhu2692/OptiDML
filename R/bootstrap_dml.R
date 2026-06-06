#' Bootstrap DML
#'
#' Bootstrap confidence interval.
#'
#' @export

bootstrap_dml <- function(
    data,
    n_boot = 100
){

    estimates <- numeric(n_boot)

    for(i in seq_len(n_boot)){

        idx <- sample(
            nrow(data),
            replace = TRUE
        )

        boot_data <- data[idx, ]

        fit <- run_dml(
            boot_data,
            n_folds = 3
        )

      safe_extract_coef <- function(fit){
         if (is.null(fit$coef)) return(NA)
         if (length(fit$coef) == 0) return(NA)
         return(fit$coef[1])
      }
        estimates[i] <- safe_extract_coef(fit)

    }

    estimates

}