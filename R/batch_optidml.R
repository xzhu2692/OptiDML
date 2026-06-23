#' Batch OptiDML execution
#'
#' @param exposure_list Named list of exposure datasets.
#' @param outcome_data Outcome dataset.
#'
#' @return Batch result table.
#' @export

batch_optidml <- function(
    exposure_list,
    outcome_data
){

    res <- lapply(names(exposure_list), function(x){

        optidml_log(
            paste("Running exposure:", x)
        )

        out <- safe_run({

            dat <- harmonise_gwas(
                exposure_list[[x]],
                outcome_data
            )

            validate_input(dat)

            fit <- run_dml(dat)

            data.frame(
                Exposure = x,
                Estimate = fit$estimate,
                SE = fit$se,
                P = fit$p
            )
        })

        if(is.list(out) && isTRUE(out$error)){
            return(data.frame(
                Exposure = x,
                Estimate = NA_real_,
                SE = NA_real_,
                P = NA_real_,
                Error = out$message
            ))
        }

        out$Error <- NA_character_
        out
    })

    do.call(rbind, res)
}
