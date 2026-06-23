#' Submission hardening engine
#'
#' Generate files needed before software submission.
#'
#' @param dir Output directory.
#'
#' @return Directory path.
#' @export

submission_hardening_engine <- function(
    dir = "submission_hardening"
){

    dir.create(
        dir,
        showWarnings = FALSE,
        recursive = TRUE
    )

    writeLines(
        bioinformatics_app_note(),
        file.path(dir, "bioinformatics_application_note.md")
    )

    utils::write.csv(
        cran_readiness(),
        file.path(dir, "cran_readiness.csv"),
        row.names = FALSE
    )

    utils::write.csv(
        joss_readiness(),
        file.path(dir, "joss_readiness.csv"),
        row.names = FALSE
    )

    writeLines(
        zenodo_release_note(),
        file.path(dir, "zenodo_release_note.txt")
    )

    writeLines(
        citation_engine(),
        file.path(dir, "citation.txt")
    )

    dir
}
