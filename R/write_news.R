#' Write NEWS.md
#'
#' @param version Version number.
#' @param file Output file.
#'
#' @return File path.
#' @export

write_news <- function(
    version = "1.0.0",
    file = "NEWS.md"
){

    txt <- paste0(
        "# OptiDML ", version, "\n\n",
        "## Major features\n\n",
        "- Classical Mendelian randomization estimators\n",
        "- Double machine learning causal inference\n",
        "- Ensemble and Bayesian uncertainty-aware DML\n",
        "- Multi-omics, spatial-omics and disease atlas modules\n",
        "- Drug target discovery and therapeutic repurposing engines\n",
        "- Clinical trial prioritization framework\n",
        "- Automated manuscript, reviewer response and submission package generation\n",
        "- Project website, vignette and release automation\n"
    )

    writeLines(txt, file)

    file
}
