#' Robust GWAS harmonisation v2
#'
#' @param exposure Exposure GWAS data.
#' @param outcome Outcome GWAS data.
#' @param remove_mismatch Remove mismatched variants.
#'
#' @return List with data and audit.
#' @export

harmonise_gwas_v2 <- function(
    exposure,
    outcome,
    remove_mismatch = TRUE
){

    check_required_gwas_columns(
        exposure,
        "exposure"
    )

    check_required_gwas_columns(
        outcome,
        "outcome"
    )

    merged <- merge(
        exposure,
        outcome,
        by = "SNP"
    )

    merged <- flip_outcome_alleles(
        merged
    )

    if(remove_mismatch){
        merged <- merged[
            merged$allele_status != "mismatch",
        ]
    }

    rownames(merged) <- NULL

    list(
        data = merged,
        audit = harmonisation_audit(
            merged
        )
    )
}
