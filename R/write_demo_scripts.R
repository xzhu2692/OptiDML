#' Write demo scripts
#'
#' @param dir Output directory.
#'
#' @return Directory path.
#' @export

write_demo_scripts <- function(dir = "demo_scripts"){

    dir.create(dir, showWarnings = FALSE, recursive = TRUE)

    writeLines(
        c(
            "library(OptiDML)",
            "res <- demo_basic_workflow()",
            "print(res$model)"
        ),
        file.path(dir, "demo_basic_workflow.R")
    )

    writeLines(
        c(
            "library(OptiDML)",
            "atlas <- demo_disease_atlas()",
            "plot_disease_causal_atlas(atlas)"
        ),
        file.path(dir, "demo_disease_atlas.R")
    )

    writeLines(
        c(
            "library(OptiDML)",
            "atlas <- demo_spatial_atlas()",
            "export_spatial_atlas(atlas)"
        ),
        file.path(dir, "demo_spatial_atlas.R")
    )

    dir
}
