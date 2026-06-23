#' Robust MR report
#'
#' @param data Harmonised data.
#'
#' @return List.
#' @export

robust_mr_report <- function(data){

    sens <- sensitivity_report(
        data
    )

    out <- outlier_summary(
        data
    )

    list(
        sensitivity = sens,
        outliers = out,
        generated_at = Sys.time()
    )
}
