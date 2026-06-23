#' Final release engine
#'
#' Generate release, website and submission hardening files.
#'
#' @param dir Output directory.
#'
#' @return List of outputs.
#' @export

final_release_engine <- function(
    dir = "OptiDML_final_release"
){

    dir.create(
        dir,
        showWarnings = FALSE,
        recursive = TRUE
    )

    files <- list(
        website = project_website_engine(),
        news = write_news(),
        hardening = submission_hardening_engine(
            file.path(dir, "submission")
        )
    )

    writeLines(
        "OptiDML final release package prepared.",
        file.path(dir, "RELEASE_STATUS.txt")
    )

    files
}
