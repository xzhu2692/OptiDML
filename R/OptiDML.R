#' OptiDML Main Interface
#'
#' Main entry function for OptiDML.
#'
#' Read exposure and outcome GWAS VCF data,
#' harmonize variants and fit Double Machine
#' Learning Mendelian Randomization models.
#'
#' @param exposure_vcf Exposure GWAS VCF file path.
#' @param outcome_vcf Outcome GWAS VCF file path.
#' @param exposure_id Exposure study identifier.
#' @param outcome_id Outcome study identifier.
#' @param p_threshold Instrument selection p threshold.
#' @param F_threshold Instrument strength threshold.
#'
#' @return List containing:
#' \describe{
#' \item{model}{Fitted OptiDML model}
#' \item{results}{Causal estimates}
#' \item{harmonised_data}{Merged harmonized data}
#' }
#'
#' @export

OptiDML <- function(

    exposure_vcf,
    outcome_vcf,
    exposure_id,
    outcome_id,
    p_threshold=5e-8,
    F_threshold=10

){

    message(
        "Reading exposure data..."
    )

    exp_raw <-
        read_gwas_vcf(
            exposure_vcf
        )

    message(
        "Reading outcome data..."
    )

    out_raw <-
        read_gwas_vcf(
            outcome_vcf
        )

    exp_col <-
        get_study_column(
            exp_raw,
            exposure_id
        )

    out_col <-
        get_study_column(
            out_raw,
            outcome_id
        )

    exp_dat <-
        parse_vcf(
            exp_raw,
            exp_col,
            TRUE
        )

    out_dat <-
        parse_vcf(
            out_raw,
            out_col,
            FALSE
        )

    exp_dat <-
        filter_iv(
            exp_dat,
            p_threshold,
            F_threshold
        )

    merged <-
        harmonise_gwas(
            exp_dat,
            out_dat
        )

    model <-
        run_dml(
            merged
        )

    results <-
        extract_results(
            model
        )

    list(

        model=model,

        results=results,

        harmonised_data=merged

    )

}
