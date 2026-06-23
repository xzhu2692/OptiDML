#' Result schema
#'
#' @return Expected result schema.
#' @export

result_schema <- function(){

    data.frame(
        Field = c(
            "model",
            "results",
            "bootstrap",
            "importance",
            "sensitivity",
            "bayesian",
            "shap",
            "snp_influence",
            "confidence",
            "metadata"
        ),
        Description = c(
            "Main OptiDML fitted model",
            "Primary causal estimates",
            "Bootstrap uncertainty",
            "Feature importance",
            "Sensitivity analysis outputs",
            "Bayesian uncertainty",
            "SHAP-style attribution",
            "SNP influence diagnostics",
            "Causal confidence score",
            "Run metadata"
        ),
        Required = c(
            TRUE,
            TRUE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE
        ),
        stringsAsFactors = FALSE
    )
}
