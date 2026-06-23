#' MVMR summary
#'
#' @param fit MVMR result.
#'
#' @return Data frame.
#' @export

mvmr_summary <- function(fit){

    data.frame(
        Exposure = seq_along(
            fit$estimate
        ),
        Estimate = fit$estimate,
        SE = fit$se
    )
}
