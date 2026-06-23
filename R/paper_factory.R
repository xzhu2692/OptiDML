#' One-click paper factory
#'
#' @param result result
#' @param dir output folder
#'
#' @export

paper_factory <- function(

        result,
        dir="paper_package"

){

    dir.create(
        dir,
        FALSE,
        TRUE
    )

    writeLines(

        build_manuscript(
            result
        ),

        file.path(
            dir,
            "manuscript.md"
        )

    )

    writeLines(

        clinical_report(
            result
        ),

        file.path(
            dir,
            "clinical_report.txt"
        )

    )

}
