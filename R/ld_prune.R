#' LD Clumping for Instrumental Variables
#'
#' Remove correlated SNPs.
#'
#' @param exposure_data Exposure dataset.
#' @param clump_kb Window size.
#' @param clump_r2 LD threshold.
#'
#' @return Independent SNPs.
#' @export

ld_prune <- function(
    exposure_data,
    clump_kb = 10000,
    clump_r2 = 0.001
){

    tmp <- data.frame(

        SNP =
            exposure_data$SNP_id,

        pval =
            exposure_data$pval

    )

    clumped <- TwoSampleMR::clump_data(

        tmp,

        clump_kb = clump_kb,

        clump_r2 = clump_r2

    )

    exposure_data[
        exposure_data$SNP_id %in%
            clumped$SNP,
    ]

}
