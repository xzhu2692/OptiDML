#' SNP influence diagnostics
#'
#' Estimate SNP influence on DML
#'
#' @param data Harmonised data
#'
#' @return Data frame
#' @export

snp_influence <- function(data){

    base <- run_dml(
        data
    )$estimate

    effects <- numeric(
        nrow(data)
    )

    for(i in seq_len(
        nrow(data)
    )){

        tmp <- data[-i,]

        fit <- run_dml(
            tmp
        )

        effects[i] <- abs(
            fit$estimate-base
        )

    }

    data.frame(

        SNP=data$SNP,

        Influence=effects

    )

}
