#' Write OptiDML project template
#'
#' @param dir Output directory.
#'
#' @return Directory path.
#' @export

write_project_template <- function(dir = "OptiDML_project"){

    dir.create(
        dir,
        showWarnings = FALSE,
        recursive = TRUE
    )

    dir.create(
        file.path(dir, "data"),
        showWarnings = FALSE
    )

    dir.create(
        file.path(dir, "results"),
        showWarnings = FALSE
    )

    manifest <- data.frame(
        id = c("exposure", "outcome"),
        type = c("gwas", "gwas"),
        path = c("data/exposure.csv", "data/outcome.csv")
    )

    utils::write.csv(
        manifest,
        file.path(dir, "manifest.csv"),
        row.names = FALSE
    )

    writeLines(
        c(
            "library(OptiDML)",
            "project <- load_manifest_project('manifest.csv')",
            "dat <- harmonise_gwas(project$exposure, project$outcome)",
            "fit <- run_dml(dat)",
            "print(fit)"
        ),
        file.path(dir, "run_project.R")
    )

    dir
}
