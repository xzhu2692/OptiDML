#' Write CITATION.cff
#'
#' @param file Output file.
#'
#' @return File path.
#' @export

write_citation_cff <- function(file = "CITATION.cff"){

    txt <- paste0(
        "cff-version: 1.2.0\n",
        "title: \"OptiDML: An optimized double machine learning framework for Mendelian randomization\"\n",
        "message: \"If you use OptiDML, please cite this software.\"\n",
        "type: software\n",
        "authors:\n",
        "  - family-names: Zheng\n",
        "    given-names: Lu\n",
        "version: 1.0.0\n",
        "date-released: ", Sys.Date(), "\n",
        "license: MIT\n"
    )

    writeLines(txt, file)

    file
}
