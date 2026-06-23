#' Harmonisation audit
#'
#' @param data Harmonised candidate data.
#'
#' @return Audit table.
#' @export

harmonisation_audit <- function(data){

    if(!"allele_status" %in% names(data)){
        stop("Input must contain allele_status.")
    }

    as.data.frame(
        table(data$allele_status),
        stringsAsFactors = FALSE
    )
}
