#' Create a Reproducible Bundle
#'
#' Package the analysis results and code into a self-contained reproducible bundle.
#'
#' @param results A list containing the full output of `pipeline_optidml()`.
#' @param output_dir Directory where the bundle will be saved.
#'
#' @return Invisibly returns the path to the bundle directory.
#' @export
#' @importFrom utils sessionInfo
reproducible_bundle <- function(results, output_dir = "bundle") {

    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

    # Save session info
    writeLines(
        capture.output(utils::sessionInfo()),
        file.path(output_dir, "session_info.txt")
    )

    # Save results as RDS
    saveRDS(results, file.path(output_dir, "results.rds"))

    # Copy source code (if available)
    if (dir.exists("R")) {
        file.copy("R", output_dir, recursive = TRUE)
    }

    message("Bundle created at: ", output_dir)
    invisible(output_dir)
}
