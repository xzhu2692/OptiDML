#' Export disease causal atlas
#'
#' @param atlas Disease causal atlas object.
#' @param dir Output directory.
#'
#' @return Directory path.
#' @export

export_disease_atlas <- function(
    atlas,
    dir = "disease_causal_atlas"
){

    dir.create(
        dir,
        showWarnings = FALSE,
        recursive = TRUE
    )

    utils::write.csv(
        atlas$screen,
        file.path(dir, "full_screen.csv"),
        row.names = FALSE
    )

    utils::write.csv(
        atlas$significant,
        file.path(dir, "significant_results.csv"),
        row.names = FALSE
    )

    saveRDS(
        atlas,
        file.path(dir, "disease_causal_atlas.rds")
    )

    dir
}
