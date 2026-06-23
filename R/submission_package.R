#' Build submission package
#'
#' @param result result
#' @param output_dir folder
#'
#' @export

submission_package <- function(
        result,
        output_dir="submission"
){

    dir.create(
        output_dir,
        FALSE,
        TRUE
    )

    writeLines(

        build_manuscript(
            result
        ),

        file.path(
            output_dir,
            "manuscript.md"
        )
    )

    dashboard_html(

        result,

        file.path(
            output_dir,
            "dashboard.html"
        )
    )

}
