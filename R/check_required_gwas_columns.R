#' Check required GWAS columns
#'
#' @param data GWAS data.
#' @param type exposure or outcome.
#'
#' @return TRUE invisibly.
#' @export

check_required_gwas_columns <- function(
    data,
    type = "exposure"
){

    if(type == "exposure"){
        required <- c(
            "SNP",
            "beta.exposure",
            "se.exposure",
            "effect_allele.exposure",
            "other_allele.exposure"
        )
    } else {
        required <- c(
            "SNP",
            "beta.outcome",
            "se.outcome",
            "effect_allele.outcome",
            "other_allele.outcome"
        )
    }

    missing <- setdiff(
        required,
        names(data)
    )

    if(length(missing) > 0){
        stop(
            paste(
                "Missing columns:",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}
