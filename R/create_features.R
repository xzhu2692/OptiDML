#' Create SNP Features for DML
#'
#' Generate SNP-level covariates.
#'
#' @param data Harmonised GWAS data.
#'
#' @return Data frame with engineered features.
#'
#' @export

create_features <- function(data){

    if(!"F_statistic" %in% names(data)){

        if("F_statistic.x" %in% names(data)){

            data$F_statistic <- data$F_statistic.x

        } else {

            stop("F_statistic column not found")

        }
    }

    data$z_exposure <-
        data$beta.exposure /
        data$se.exposure

    data$abs_beta_exposure <-
        abs(data$beta.exposure)

    data$logF <-
        log(data$F_statistic + 1)

    data
}
