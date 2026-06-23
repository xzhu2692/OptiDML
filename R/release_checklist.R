#' Release checklist
#'
#' @return Data frame.
#' @export

release_checklist <- function(){

    data.frame(
        Item = c(
            "R CMD check",
            "Unit tests",
            "README",
            "Vignette",
            "License",
            "GitHub release",
            "Zenodo DOI",
            "Example dataset",
            "Citation file",
            "Manuscript draft"
        ),
        Required = TRUE,
        Status = "pending",
        stringsAsFactors = FALSE
    )
}
