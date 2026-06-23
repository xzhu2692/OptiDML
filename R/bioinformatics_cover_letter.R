#' Bioinformatics Cover Letter
#'
#' Generate a cover letter tailored for bioinformatics and genomics journals,
#' summarizing the key findings and methodological innovations.
#'
#' @param title The manuscript title. If missing, a default title is used.
#'
#' @return A character string containing the cover letter text.
#' @export
bioinformatics_cover_letter <- function(title) {
    if (missing(title)) {
        title <- "OptiDML: an uncertainty-aware double machine learning framework for Mendelian randomization"
    }
    paste0(
        "Dear Editor,\n\n",
        "We are pleased to submit our manuscript entitled \"",
        title,
        "\" for consideration as an Applications Note. ",
        "OptiDML provides an integrated R framework for Mendelian randomization, ",
        "double machine learning, ensemble modelling, Bayesian uncertainty ",
        "estimation, sensitivity analysis, and automated reporting.\n\n",
        "The package is designed to support reproducible causal inference using ",
        "GWAS summary statistics and GWAS-VCF inputs, with outputs suitable for ",
        "software publication and applied biomedical research.\n\n",
        "Sincerely,\n",
        "The authors"
    )
}
