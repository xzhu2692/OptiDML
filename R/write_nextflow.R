#' Write Nextflow skeleton
#'
#' @param file Output nextflow file.
#'
#' @return File path.
#' @export

write_nextflow <- function(file = "main.nf"){

    txt <- paste0(
        "process OptiDML {\n",
        "  input:\n",
        "  path exposure\n",
        "  path outcome\n\n",
        "  output:\n",
        "  path 'results'\n\n",
        "  script:\n",
        "  \"\"\"\n",
        "  Rscript run_optidml.R ${exposure} ${outcome}\n",
        "  \"\"\"\n",
        "}\n"
    )

    writeLines(txt, file)

    file
}
