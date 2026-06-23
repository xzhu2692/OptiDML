#' Generate JOSS paper template
#'
#' @return Character.
#' @export

joss_paper_template <- function(){

    paste0(
        "---\n",
        "title: 'OptiDML: An optimized double machine learning framework for Mendelian randomization'\n",
        "tags:\n",
        "  - R\n",
        "  - Mendelian randomization\n",
        "  - causal inference\n",
        "  - double machine learning\n",
        "authors:\n",
        "  - name: Lu Zheng\n",
        "    affiliation: 1\n",
        "affiliations:\n",
        "  - name: Independent researcher\n",
        "    index: 1\n",
        "date: ", Sys.Date(), "\n",
        "bibliography: paper.bib\n",
        "---\n\n",
        "# Summary\n\n",
        "OptiDML is an R package for uncertainty-aware Mendelian randomization ",
        "integrating classical MR, double machine learning, ensemble learners, ",
        "Bayesian uncertainty, sensitivity analyses, automated reporting, and ",
        "publication-oriented workflows.\n\n",
        "# Statement of need\n\n",
        "Existing MR workflows often separate instrument selection, sensitivity ",
        "analysis, machine learning, uncertainty propagation, and reporting. ",
        "OptiDML provides a unified framework for end-to-end causal analysis.\n"
    )
}
