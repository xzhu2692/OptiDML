#' Generate submission ZIP
#'
#' @param result OptiDML result.
#' @param dir Output directory.
#' @param zipfile Output zip file.
#'
#' @return Zip file path.
#' @export

generate_submission_zip <- function(
    result,
    dir = "submission_package",
    zipfile = "submission_package.zip"
){

    dir.create(dir, showWarnings = FALSE, recursive = TRUE)

    writeLines(
        write_methods_section(result),
        file.path(dir, "methods.txt")
    )

    writeLines(
        write_results_section(result),
        file.path(dir, "results.txt")
    )

    writeLines(
        write_cover_letter(),
        file.path(dir, "cover_letter.txt")
    )

    writeLines(
        reviewer_response_engine(result),
        file.path(dir, "reviewer_response.txt")
    )

    saveRDS(
        result,
        file.path(dir, "optidml_result.rds")
    )

    old <- getwd()
    on.exit(setwd(old), add = TRUE)

    setwd(dir)

    utils::zip(
        zipfile = file.path(old, zipfile),
        files = list.files(".", recursive = TRUE)
    )

    file.path(old, zipfile)
}
