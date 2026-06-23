#' Autopilot OptiDML v2
#'
#' @param exposure_vcf Exposure VCF.
#' @param outcome_vcf Outcome VCF.
#' @param output_dir Output directory.
#'
#' @return Full OptiDML object.
#' @export

autopilot_optidml_v2 <- function(
    exposure_vcf,
    outcome_vcf,
    output_dir = "OptiDML_autopilot_v2"
){

    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

    res <- pipeline_optidml(
        exposure_vcf = exposure_vcf,
        outcome_vcf = outcome_vcf,
        output_dir = output_dir
    )

    res$bma <- bma_dml(
        res$harmonised_data
    )

    res$dag <- causal_dag_discovery(res)

    res$reviewer_simulation <- reviewer_simulator(res)

    res$clinical <- clinical_decision_support(res)

    generate_submission_zip(
        res,
        dir = file.path(output_dir, "submission"),
        zipfile = file.path(output_dir, "submission.zip")
    )

    res
}
