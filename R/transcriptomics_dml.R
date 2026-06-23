#' Transcriptomics DML screen
#'
#' @param gene_list Named list of gene expression GWAS datasets.
#' @param outcome_data Outcome GWAS data.
#'
#' @return Data frame.
#' @export

transcriptomics_dml <- function(gene_list, outcome_data){

    res <- lapply(names(gene_list), function(gene){

        dat <- harmonise_gwas(
            gene_list[[gene]],
            outcome_data
        )

        fit <- try(run_dml(dat), silent = TRUE)

        if(inherits(fit, "try-error")){
            return(data.frame(
                Gene = gene,
                Estimate = NA_real_,
                SE = NA_real_,
                P = NA_real_
            ))
        }

        data.frame(
            Gene = gene,
            Estimate = fit$estimate,
            SE = fit$se,
            P = fit$p
        )
    })

    out <- do.call(rbind, res)
    out$FDR <- stats::p.adjust(out$P, method = "BH")
    out
}
