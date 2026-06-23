#' SLURM script generator
#'
#' @param job_name Job name.
#' @param script R script path.
#' @param cores Number of cores.
#' @param memory Memory request.
#' @param time Time request.
#' @param file Output script.
#'
#' @return File path.
#' @export

slurm_script_generator <- function(
    job_name = "OptiDML",
    script = "run_optidml.R",
    cores = 8,
    memory = "32G",
    time = "24:00:00",
    file = "optidml.slurm"
){

    txt <- paste0(
        "#!/bin/bash\n",
        "#SBATCH --job-name=", job_name, "\n",
        "#SBATCH --cpus-per-task=", cores, "\n",
        "#SBATCH --mem=", memory, "\n",
        "#SBATCH --time=", time, "\n",
        "#SBATCH --output=", job_name, "_%j.out\n\n",
        "module load R\n",
        "Rscript ", script, "\n"
    )

    writeLines(
        txt,
        file
    )

    file
}
