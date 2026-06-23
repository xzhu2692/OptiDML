#' Imaging-omics DML
#'
#' Run DML for imaging-derived phenotypes.
#'
#' @param imaging_list Named list of imaging GWAS datasets.
#' @param outcome_data Outcome GWAS data.
#'
#' @return Data frame.
#' @export

imaging_omics <- function(imaging_list, outcome_data){

    res <- lapply(names(imaging_list), function(idp){

        dat <- harmonise_gwas(
            imaging_list[[idp]],
            outcome_data
        )

        fit <- try(run_dml(dat), silent = TRUE)

        if(inherits(fit, "try-error")){
            return(data.frame(
                Feature = idp,
                Estimate = NA_real_,
                SE = NA_real_,
                P = NA_real_
            ))
        }

        data.frame(
            Feature = idp,
            Estimate = fit$estimate,
            SE = fit$se,
            P = fit$p
        )
    })

    out <- do.call(rbind, res)
    out$FDR <- stats::p.adjust(out$P, method = "BH")
    out
}
