#' Zenodo release note
#'
#' @param version Version.
#'
#' @return Character.
#' @export

zenodo_release_note <- function(version = "1.0.0"){

    paste0(
        "OptiDML v", version, " release\n\n",
        "This release includes Mendelian randomization, double machine learning, ",
        "ensemble DML, Bayesian uncertainty, multi-omics and spatial causal discovery, ",
        "disease causal atlas construction, drug target discovery, therapeutic ",
        "repurposing, clinical trial prioritization, and automated manuscript generation."
    )
}
