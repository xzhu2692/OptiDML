#' Disease causal screen
#'
#' Run causal screening across multiple exposures and outcomes.
#'
#' @param exposure_list Named list of exposure GWAS datasets.
#' @param outcome_list Named list of outcome GWAS datasets.
#'
#' @return Disease-causal screening table.
#' @export

disease_causal_screen <- function(exposure_list, outcome_list){

    res <- list()

    idx <- 1

    for(exp_name in names(exposure_list)){

        for(out_name in names(outcome_list)){

            dat <- try(
                harmonise_gwas(
                    exposure_list[[exp_name]],
                    outcome_list[[out_name]]
                ),
                silent = TRUE
            )

            if(inherits(dat, "try-error")){
                next
            }

            fit <- try(
                run_dml(dat),
                silent = TRUE
            )

            if(inherits(fit, "try-error")){
                next
            }

            res[[idx]] <- data.frame(
                Exposure = exp_name,
                Outcome = out_name,
                Estimate = fit$estimate,
                SE = fit$se,
                P = fit$p
            )

            idx <- idx + 1
        }
    }

    if(length(res) == 0){
        return(data.frame())
    }

    out <- do.call(rbind, res)

    out$FDR <- stats::p.adjust(
        out$P,
        method = "BH"
    )

    out
}
