#' Protein-wide OptiDML screen
#'
#' @param exposure_list Named list of protein exposure datasets.
#' @param outcome_data Outcome GWAS data.
#'
#' @return Screening table.
#' @export

protein_screen <- function(exposure_list, outcome_data){

    res <- lapply(names(exposure_list), function(protein){

        dat <- harmonise_gwas(
            exposure_list[[protein]],
            outcome_data
        )

        fit <- try(run_dml(dat), silent = TRUE)

        if(inherits(fit, "try-error")){
            return(data.frame(
                Protein = protein,
                Estimate = NA_real_,
                SE = NA_real_,
                P = NA_real_
            ))
        }

        data.frame(
            Protein = protein,
            Estimate = fit$estimate,
            SE = fit$se,
            P = fit$p
        )
    })

    out <- do.call(rbind, res)
    out$FDR <- stats::p.adjust(out$P, method = "BH")
    out
}
