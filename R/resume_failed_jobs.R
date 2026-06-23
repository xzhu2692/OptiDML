#' Resume failed jobs
#'
#' @param batch_result Previous batch result.
#' @param exposure_list Exposure list.
#' @param outcome_data Outcome data.
#'
#' @return Batch result.
#' @export

resume_failed_jobs <- function(
    batch_result,
    exposure_list,
    outcome_data
){

    if(!"Error" %in% names(batch_result)){
        stop("batch_result must contain Error column.")
    }

    failed <- batch_result$Exposure[
        !is.na(batch_result$Error)
    ]

    if(length(failed) == 0){
        return(batch_result)
    }

    rerun <- exposure_list[
        failed
    ]

    new_res <- batch_optidml(
        rerun,
        outcome_data
    )

    ok <- batch_result[
        is.na(batch_result$Error),
    ]

    rbind(
        ok,
        new_res
    )
}
