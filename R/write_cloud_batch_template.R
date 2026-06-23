#' Write cloud batch template
#'
#' @param file Output YAML.
#'
#' @return File path.
#' @export

write_cloud_batch_template <- function(file = "cloud_batch.yaml"){

    txt <- paste0(
        "job:\n",
        "  name: optidml-cloud-job\n",
        "  image: optidml:latest\n",
        "  command: Rscript run_optidml.R exposure.vcf.gz outcome.vcf.gz\n",
        "  resources:\n",
        "    cpu: 8\n",
        "    memory: 32G\n"
    )

    writeLines(txt, file)

    file
}
