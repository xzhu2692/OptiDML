#' Parallel batch OptiDML
#'
#' @param exposure_list Named list of exposure datasets.
#' @param outcome_data Outcome dataset.
#' @param cores Number of cores.
#'
#' @return Batch result table.
#' @export

parallel_batch_optidml <- function(
    exposure_list,
    outcome_data,
    cores = 2
){

    if(.Platform$OS.type == "windows"){
        res <- lapply(
            names(exposure_list),
            function(x){

                optidml_log(
                    paste("Running exposure:", x)
                )

                safe_run({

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
            }
        )
    } else {
        res <- parallel::mclapply(
            names(exposure_list),
            function(x){

                optidml_log(
                    paste("Running exposure:", x)
                )

                safe_run({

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
            },
            mc.cores = cores
        )
    }

    out <- lapply(seq_along(res), function(i){

        x <- names(exposure_list)[i]

        if(is.list(res[[i]]) && isTRUE(res[[i]]$error)){
            return(data.frame(
                Exposure = x,
                Estimate = NA_real_,
                SE = NA_real_,
                P = NA_real_,
                Error = res[[i]]$message
            ))
        }

        res[[i]]$Error <- NA_character_
        res[[i]]
    })

    do.call(rbind, out)
}
