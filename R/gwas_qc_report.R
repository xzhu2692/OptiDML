#' GWAS QC report
#'
#' @param before Original data.
#' @param after Cleaned data.
#'
#' @return QC summary.
#' @export

gwas_qc_report <- function(
    before,
    after
){

    data.frame(
        N_before = nrow(before),
        N_after = nrow(after),
        Removed = nrow(before) - nrow(after),
        RetentionRate = nrow(after) / nrow(before)
    )
}
