#' Write manuscript discussion
#'
#' @param result OptiDML result.
#'
#' @return Character.
#' @export

write_discussion <- function(result){

    paste0(
        "These findings demonstrate the utility of OptiDML as an integrated ",
        "framework for uncertainty-aware causal inference. By combining classical ",
        "Mendelian randomization, double machine learning, ensemble estimation, ",
        "Bayesian uncertainty analysis, sensitivity testing, and automated reporting, ",
        "the framework addresses several limitations of conventional MR pipelines. ",
        "The modular architecture further enables extension to multi-omics, spatial ",
        "omics, disease atlas construction, drug target discovery, therapeutic ",
        "repurposing, and clinical trial prioritization. Nevertheless, causal ",
        "interpretation remains dependent on the validity of genetic instruments, ",
        "absence of unaccounted pleiotropy, ancestry-specific generalizability, and ",
        "the quality of GWAS summary statistics. Future work should validate candidate ",
        "mechanisms experimentally and extend the framework to prospective clinical ",
        "datasets."
    )
}
