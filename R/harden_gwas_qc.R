#' Harden GWAS QC
#'
#' @param data GWAS data.
#' @param remove_palindromic Remove palindromic variants.
#'
#' @return List with cleaned data and QC report.
#' @export

harden_gwas_qc <- function(
    data,
    remove_palindromic = TRUE
){

    before <- data

    data <- remove_invalid_snps(
        data
    )

    if(remove_palindromic){
        data <- remove_palindromic_snps(
            data
        )
    }

    list(
        data = data,
        report = gwas_qc_report(
            before,
            data
        )
    )
}
