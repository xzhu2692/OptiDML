#' Metabolomics DML screen
#'
#' @param metabolite_list Named list of metabolite GWAS datasets.
#' @param outcome_data Outcome GWAS data.
#'
#' @return Data frame.
#' @export

metabolomics_dml <- function(metabolite_list, outcome_data){

    res <- lapply(names(metabolite_list), function(met){

        dat <- harmonise_gwas(
            metabolite_list[[met]],
            outcome_data
        )

        fit <- try(run_dml(dat), silent = TRUE)

        if(inherits(fit, "try-error")){
            return(data.frame(
                Metabolite = met,
                Estimate = NA_real_,
                SE = NA_real_,
                P = NA_real_
            ))
        }

        data.frame(
            Metabolite = met,
            Estimate = fit$estimate,
            SE = fit$se,
            P = fit$p
        )
    })

    out <- do.call(rbind, res)
    out$FDR <- stats::p.adjust(out$P, method = "BH")
    out
}
