
#' Project case registry
#'
#' @return Data frame.
#' @export

project_case_registry <- function(){

    data.frame(
        Project = c(
            "Breastfeeding-Brain",
            "Vegetable-BMI-CAD",
            "Microbiome-Disease",
            "Brain-Hematology"
        ),
        Status = "validated",
        stringsAsFactors = FALSE
    )
}

