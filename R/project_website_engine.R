#' Project website engine
#'
#' Generate files required for website and release.
#'
#' @return Output files.
#' @export

project_website_engine <- function(){

    files <- c(
        write_readme(),
        write_vignette(),
        write_pkgdown_config(),
        write_citation_cff(),
        write_github_actions()
    )

    files
}
