#' Function lifecycle status
#'
#' @param function_name Function name.
#'
#' @return Lifecycle status.
#' @export

lifecycle_status <- function(function_name){

    stable <- c(
        "run_dml",
        "pipeline_optidml",
        "mr_ivw",
        "mr_egger",
        "run_all_mr",
        "bayesian_uncertainty",
        "multimodal_causal_engine",
        "spatial_multiomics_engine",
        "disease_causal_atlas",
        "drug_target_engine",
        "therapeutic_repurposing_engine",
        "clinical_trial_engine",
        "manuscript_full",
        "deployment_engine"
    )

    if(function_name %in% stable){
        return("stable")
    }

    "experimental"
}
