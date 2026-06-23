#' Generate methods figure text
#'
#' @return Character.
#' @export

methods_figure_text <- function(){

    paste(
        "GWAS-VCF input",
        "Instrument filtering",
        "LD pruning",
        "Harmonisation",
        "Classical MR",
        "Double Machine Learning",
        "Ensemble DML",
        "Bayesian uncertainty",
        "SHAP interpretation",
        "Automated manuscript output",
        sep = " -> "
    )
}
