#' Remove palindromic SNPs
#'
#' @param data Harmonised data.
#'
#' @return Data without palindromic SNPs.
#' @export

remove_palindromic_snps <- function(data){

    ea <- if("effect_allele.exposure" %in% names(data)){
        data$effect_allele.exposure
    } else {
        data$effect_allele
    }

    oa <- if("other_allele.exposure" %in% names(data)){
        data$other_allele.exposure
    } else {
        data$other_allele
    }

    pal <- paste0(
        toupper(ea),
        toupper(oa)
    ) %in% c(
        "AT",
        "TA",
        "CG",
        "GC"
    )

    data <- data[
        !pal,
    ]

    rownames(data) <- NULL

    data
}
