#' Release engine
#'
#' @param dir Output directory.
#'
#' @return Directory.
#' @export

release_engine <- function(dir = "OptiDML_release_files"){

    dir.create(dir, showWarnings = FALSE, recursive = TRUE)

    writeLines(
        joss_paper_template(),
        file.path(dir, "paper.md")
    )

    writeLines(
        bioinformatics_cover_letter(),
        file.path(dir, "cover_letter.txt")
    )

    writeLines(
        citation_engine(),
        file.path(dir, "CITATION.txt")
    )

    old <- getwd()
    on.exit(setwd(old), add = TRUE)

    setwd(dir)

    utils::zip(
        zipfile = file.path(old, "OptiDML_release_files.zip"),
        files = list.files(".", recursive = TRUE)
    )

    file.path(old, "OptiDML_release_files.zip")
}
