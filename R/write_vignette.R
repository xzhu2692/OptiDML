#' Write OptiDML vignette
#'
#' @param file Output vignette file.
#'
#' @return File path.
#' @export

write_vignette <- function(file = "vignettes/OptiDML_workflow.Rmd"){

    dir.create("vignettes", showWarnings = FALSE, recursive = TRUE)

    txt <- paste0(
        "---\n",
        "title: \"OptiDML Workflow\"\n",
        "output: rmarkdown::html_vignette\n",
        "vignette: >\n",
        "  %\\VignetteIndexEntry{OptiDML Workflow}\n",
        "  %\\VignetteEngine{knitr::rmarkdown}\n",
        "  %\\VignetteEncoding{UTF-8}\n",
        "---\n\n",
        "```{r, message=FALSE}\n",
        "library(OptiDML)\n",
        "```\n\n",
        "# Overview\n\n",
        "OptiDML integrates Mendelian randomization, double machine learning, ",
        "multi-omics causal discovery, uncertainty estimation, and automated reporting.\n\n",
        "# Basic workflow\n\n",
        "```{r eval=FALSE}\n",
        "res <- pipeline_optidml('exposure.vcf.gz', 'outcome.vcf.gz')\n",
        "dashboard_report(res)\n",
        "write_full_submission(res)\n",
        "```\n"
    )

    writeLines(txt, file)

    file
}
