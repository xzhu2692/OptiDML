#' Remove invalid SNPs
#'
#' @param data GWAS data.
#'
#' @return Cleaned data.
#' @export

remove_invalid_snps <- function(data){

    if(!"SNP" %in% names(data)){
        stop("Input must contain SNP column.")
    }

    data <- data[
        !is.na(data$SNP) &
            grepl("^rs[0-9]+$", data$SNP),
    ]

    rownames(data) <- NULL

    data
}
