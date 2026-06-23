#' Deployment engine
#'
#' Generate container, workflow and reproducibility files.
#'
#' @return Generated files.
#' @export

deployment_engine <- function(){

    files <- c(
        write_dockerfile(),
        write_renv_helper(),
        write_nextflow(),
        write_snakemake(),
        write_cloud_batch_template(),
        reproducibility_manifest()
    )

    files
}
