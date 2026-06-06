#' OptiDML Main Pipeline
#'
#' Automated Double Machine Learning
#' Mendelian Randomization analysis.
#'
#' @param exposure_vcf Exposure VCF file.
#' @param outcome_vcf Outcome VCF file.
#' @param exposure_id Exposure study ID.
#' @param outcome_id Outcome study ID.
#' @param p_threshold P threshold.
#' @param F_threshold F statistic threshold.
#'
#' @return List.
#'
#' @export

OptiDML <- function(

    exposure_vcf,
    outcome_vcf,
    exposure_id,
    outcome_id,
    p_threshold = 5e-8,
    F_threshold = 10

){

    message("Reading exposure data...")

    exp_raw <-
        read_gwas_vcf(exposure_vcf)

    message("Reading outcome data...")

    out_raw <-
        read_gwas_vcf(outcome_vcf)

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

    return(

        list(

            model = model,

            results = results,

            harmonised_data = merged

        )

    )

}