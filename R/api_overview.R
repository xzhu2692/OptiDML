#' OptiDML API overview
#'
#' @return Data frame of major function families.
#' @export

api_overview <- function(){

    data.frame(
        Family = c(
            "Core causal inference",
            "MR estimators",
            "Uncertainty",
            "Multi-omics",
            "Spatial omics",
            "Disease atlas",
            "Drug discovery",
            "Clinical translation",
            "Publication automation",
            "Deployment"
        ),
        MainFunctions = c(
            "run_dml, pipeline_optidml",
            "mr_ivw, mr_egger, run_all_mr",
            "bayesian_uncertainty, posterior_causal_distribution",
            "multimodal_causal_engine, protein_screen",
            "spatial_multiomics_engine, spatial_causal_atlas",
            "disease_causal_screen, disease_causal_atlas",
            "drug_target_engine, therapeutic_repurposing_engine",
            "clinical_trial_engine, clinical_decision_support",
            "manuscript_full, write_full_submission",
            "deployment_engine, slurm_script_generator"
        ),
        Status = "stable",
        stringsAsFactors = FALSE
    )
}
