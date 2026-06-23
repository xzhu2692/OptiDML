#' Bioinformatics Applications Note draft
#'
#' @return Character.
#' @export

bioinformatics_app_note <- function(){

    paste0(
        "# Summary\n\n",
        "OptiDML is an R package for uncertainty-aware causal inference using ",
        "Mendelian randomization and double machine learning. It integrates GWAS-VCF ",
        "parsing, instrument filtering, classical MR estimators, ensemble DML, Bayesian ",
        "uncertainty estimation, multi-omics and spatial-omics modules, drug target ",
        "discovery, therapeutic repurposing, clinical trial prioritization and automated ",
        "publication workflows.\n\n",
        "# Availability and implementation\n\n",
        "OptiDML is implemented in R and designed for reproducible biomedical causal ",
        "inference using GWAS summary statistics and multi-modal omics data. The source ",
        "code, documentation and examples are available through GitHub.\n"
    )
}
