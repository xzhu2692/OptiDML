#' Filter Instrumental Variables
#'
#' Select SNPs based on significance and F-statistic.
#'
#' @param exposure_data Exposure GWAS data.
#' @param p_threshold P-value threshold.
#' @param F_threshold F statistic threshold.
#'
#' @return Filtered SNP dataset.
#'
#' @export

filter_iv <- function(
    exposure_data,
    p_threshold = 1e-5,
    F_threshold = 10
){

    exposure_data |>
      dplyr::filter(
          pval < p_threshold,
          F_statistic > F_threshold
      )

}