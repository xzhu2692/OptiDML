#' Write Snakemake skeleton
#'
#' @param file Output snakefile.
#'
#' @return File path.
#' @export

write_snakemake <- function(file = "Snakefile"){

    txt <- paste0(
        "rule all:\n",
        "    input:\n",
        "        'results/done.txt'\n\n",
        "rule optidml:\n",
        "    input:\n",
        "        exposure='exposure.vcf.gz',\n",
        "        outcome='outcome.vcf.gz'\n",
        "    output:\n",
        "        'results/done.txt'\n",
        "    shell:\n",
        "        'Rscript run_optidml.R {input.exposure} {input.outcome} && touch {output}'\n"
    )

    writeLines(txt, file)

    file
}
