
#' Project validation report
#'
#' @return Data frame.
#' @export

project_validation_report <- function(){

    x <- project_case_registry()

    data.frame(
        Projects = nrow(x),
        Validated = sum(x$Status == "validated")
    )
}

