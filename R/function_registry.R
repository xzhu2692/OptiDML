#' Function registry
#'
#' @return Data frame of exported functions and families.
#' @export

function_registry <- function(){

    data.frame(
        Function = c(
            "run_dml",
            "pipeline_optidml",
            "run_all_mr",
            "bayesian_uncertainty",
            "multimodal_causal_engine",
            "spatial_multiomics_engine",
            "disease_causal_atlas",
            "drug_target_engine",
            "clinical_trial_engine",
            "manuscript_full",
            "deployment_engine"
        ),
        Family = c(
            "core",
            "core",
            "mr",
            "uncertainty",
            "multiomics",
            "spatial",
            "atlas",
            "translation",
            "clinical",
            "publication",
            "deployment"
        ),
        Lifecycle = "stable",
        stringsAsFactors = FALSE
    )
}
