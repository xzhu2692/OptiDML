#' Detect Outliers
#'
#' Detect SNPs with extreme exposure effects.
#'
#' @param data Harmonised GWAS data.
#'
#' @return Logical vector.
#'
#' @export

detect_outliers <- function(data){

    z <- scale(
        data$beta.exposure
    )

    abs(z) > 3

}
