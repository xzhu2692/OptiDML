#' Write limitations section
#'
#' @return Character.
#' @export

write_limitations <- function(){

    paste0(
        "Several limitations should be considered. First, the validity of causal ",
        "inference depends on the relevance, independence, and exclusion-restriction ",
        "assumptions of genetic instruments. Second, residual horizontal pleiotropy ",
        "may not be fully eliminated despite sensitivity analyses. Third, estimates ",
        "derived from GWAS summary statistics may be influenced by population structure, ",
        "sample overlap, phenotype definition, and ancestry-specific effects. Fourth, ",
        "machine-learning models improve flexibility but may introduce additional ",
        "model-selection uncertainty. Finally, computational prioritization of drug ",
        "targets or clinical candidates should be interpreted as hypothesis generation ",
        "rather than direct clinical recommendation."
    )
}
