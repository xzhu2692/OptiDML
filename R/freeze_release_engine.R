#' Freeze release engine
#'
#' @param dir Output directory.
#'
#' @return Directory path.
#' @export

freeze_release_engine <- function(dir = "OptiDML_v1_freeze"){

    dir.create(
        dir,
        showWarnings = FALSE,
        recursive = TRUE
    )

    write_api_reference(
        file.path(dir, "API_REFERENCE.md")
    )

    write_user_guide(
        file.path(dir, "USER_GUIDE.md")
    )

    write_developer_guide(
        file.path(dir, "DEVELOPER_GUIDE.md")
    )

    write_migration_guide(
        file.path(dir, "MIGRATION_GUIDE.md")
    )

    writeLines(
        github_release_notes(),
        file.path(dir, "RELEASE_NOTES.md")
    )

    utils::write.csv(
        api_freeze(),
        file.path(dir, "stable_api.csv"),
        row.names = FALSE
    )

    dir
}
