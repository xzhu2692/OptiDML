#' Generate citation text
#'
#' @param title Software title.
#' @param version Version.
#'
#' @return Character.
#' @export

citation_engine <- function(
    title = "OptiDML: An optimized double machine learning framework for Mendelian randomization",
    version = "1.0.0"
){

    paste0(
        "Zheng L. ",
        title,
        ". Version ",
        version,
        ". GitHub repository and Zenodo archive."
    )
}
