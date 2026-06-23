#' Create release bundle
#'
#' @param result OptiDML result.
#' @param dir Output directory.
#'
#' @return Directory path.
#' @export

release_bundle <- function(result, dir = "OptiDML_release"){

    dir.create(dir, showWarnings = FALSE, recursive = TRUE)

    saveRDS(
        result,
        file.path(dir, "optidml_result.rds")
    )

    writeLines(
        build_manuscript(result),
        file.path(dir, "manuscript.md")
    )

    writeLines(
        reviewer_response_engine(result),
        file.path(dir, "reviewer_response.txt")
    )

    writeLines(
        methods_figure_text(),
        file.path(dir, "methods_workflow.txt")
    )

    nature_compositor(
        result,
        output_dir = file.path(dir, "figures")
    )

    file.path(dir)
}
