#' Parse GWAS VCF Data
#'
#' Parse GWAS summary statistics stored in VCF format.
#'
#' @param dt Data frame imported from VCF.
#' @param col_study Study column name.
#' @param is_exposure Logical indicating whether the data is exposure GWAS.
#'
#' @return A parsed GWAS data frame.
#'
#' @export

parse_vcf <- function(
    dt,
    col_study,
    is_exposure = FALSE
){

  dt |>
    dplyr::mutate(
      split_f = strsplit(
        as.character(.data[[col_study]]),
        ":"
      ),

      beta = as.numeric(
        sapply(split_f, `[`, 1)
      ),

      se = as.numeric(
        sapply(split_f, `[`, 2)
      ),

      lp_raw = sapply(
        split_f,
        `[`,
        3
      ),

      af = as.numeric(
        sapply(split_f, `[`, 4)
      ),

      SNP_id = paste0(
        `#CHROM`,
        ":",
        POS,
        ":",
        REF,
        ":",
        ALT
      )
    ) |>

    dplyr::mutate(

      lp = suppressWarnings(
        as.numeric(lp_raw)
      ),

      pval = ifelse(
        is.na(lp),
        NA,
        10^(-lp)
      ),

      F_statistic = if(
        is_exposure
      ){
        (beta / se)^2
      } else {
        NA_real_
      }

    ) |>

    dplyr::filter(
      !is.na(beta),
      !is.na(se),
      !is.na(pval)
    ) |>

    dplyr::select(
      -split_f,
      -lp_raw
    )

}