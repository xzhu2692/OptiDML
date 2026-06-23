#' Write full submission package
#'
#' @param result OptiDML result.
#' @param dir Output directory.
#'
#' @return Directory path.
#' @export

write_full_submission <- function(
    result,
    dir = "full_submission"
){

    dir.create(
        dir,
        showWarnings = FALSE,
        recursive = TRUE
    )

    writeLines(
        manuscript_full(result),
        file.path(dir, "manuscript.md")
    )

    writeLines(
        write_cover_letter(),
        file.path(dir, "cover_letter.txt")
    )

    writeLines(
        graphical_abstract_text(),
        file.path(dir, "graphical_abstract.txt")
    )

    writeLines(
        reviewer_response_engine(result),
        file.path(dir, "reviewer_response.txt")
    )

    writeLines(
        grant_proposal_engine(),
        file.path(dir, "grant_proposal.txt")
    )

    dir
}
