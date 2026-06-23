#' Reproducibility manifest
#'
#' @param file Output manifest file.
#'
#' @return File path.
#' @export

reproducibility_manifest <- function(file = "REPRODUCIBILITY.md"){

    txt <- paste0(
        "# Reproducibility Manifest\n\n",
        "## Software\n\n",
        "- R version: ", R.version.string, "\n",
        "- Platform: ", R.version$platform, "\n\n",
        "## Required files\n\n",
        "- DESCRIPTION\n",
        "- NAMESPACE\n",
        "- R/\n",
        "- tests/\n",
        "- vignettes/\n",
        "- README.md\n",
        "- CITATION.cff\n\n",
        "## Recommended workflow\n\n",
        "```r\n",
        "devtools::document()\n",
        "devtools::test()\n",
        "devtools::check()\n",
        "```\n"
    )

    writeLines(txt, file)

    file
}
