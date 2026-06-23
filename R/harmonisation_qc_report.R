#' Harmonisation QC report
#'
#' @param harmonised Output from harmonise_gwas_v2().
#'
#' @return Data frame.
#' @export

harmonisation_qc_report <- function(harmonised){

    dat <- harmonised$data

    data.frame(
        N = nrow(dat),
        Aligned = sum(dat$allele_status == "aligned"),
        Flipped = sum(dat$allele_status == "flip"),
        Mismatch = sum(dat$allele_status == "mismatch")
    )
}
