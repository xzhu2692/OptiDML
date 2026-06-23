#' JOSS readiness checklist
#'
#' @return Data frame.
#' @export

joss_readiness <- function(){

    data.frame(
        Item = c(
            "Statement of need",
            "Installation instructions",
            "Usage examples",
            "API documentation",
            "Automated tests",
            "Open-source license",
            "Archived release DOI",
            "Community guidelines",
            "Paper.md prepared",
            "References included"
        ),
        Required = TRUE,
        stringsAsFactors = FALSE
    )
}
