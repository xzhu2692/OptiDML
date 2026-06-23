#' Write user guide
#'
#' @param file Output file.
#'
#' @return File path.
#' @export

write_user_guide <- function(file = "USER_GUIDE.md"){

    txt <- paste0(
        "# OptiDML User Guide\n\n",
        "## Basic workflow\n\n",
        "```r\n",
        "library(OptiDML)\n",
        "dat <- example_harmonised_data()\n",
        "fit <- run_dml(dat)\n",
        "print(fit)\n",
        "```\n\n",
        "## Full pipeline\n\n",
        "```r\n",
        "res <- pipeline_optidml('exposure.vcf.gz', 'outcome.vcf.gz')\n",
        "dashboard_report(res)\n",
        "write_full_submission(res)\n",
        "```\n\n",
        "## Multi-omics workflow\n\n",
        "Use `multimodal_causal_engine()` to combine imaging, proteomics, ",
        "metabolomics, transcriptomics and single-cell outputs.\n"
    )

    writeLines(txt, file)

    file
}
