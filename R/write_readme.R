#' Write README skeleton
#'
#' @param file Output file.
#'
#' @return File path.
#' @export

write_readme <- function(file = "README.md"){

    txt <- paste0(
        "# OptiDML\n\n",
        "OptiDML is an R package for optimized double machine learning ",
        "in Mendelian randomization.\n\n",
        "## Features\n\n",
        "- GWAS-VCF parsing\n",
        "- Instrument filtering and harmonization\n",
        "- Classical MR estimators\n",
        "- Double machine learning\n",
        "- Ensemble DML\n",
        "- Bayesian uncertainty\n",
        "- SHAP-style interpretation\n",
        "- PubMed evidence layer\n",
        "- Automated manuscript and submission package generation\n\n",
        "## Installation\n\n",
        "```r\n",
        "remotes::install_github('yourname/OptiDML')\n",
        "```\n\n",
        "## Example\n\n",
        "```r\n",
        "library(OptiDML)\n",
        "res <- pipeline_optidml('exposure.vcf.gz', 'outcome.vcf.gz')\n",
        "dashboard_report(res)\n",
        "```\n"
    )

    writeLines(txt, file)

    file
}
