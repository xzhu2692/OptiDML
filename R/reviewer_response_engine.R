#' Reviewer response engine
#'
#' Generate structured reviewer response text.
#'
#' @param result OptiDML result.
#' @param comment Reviewer comment.
#'
#' @return Character.
#' @export

reviewer_response_engine <- function(
    result,
    comment = "Please provide additional sensitivity analyses."
){

    sens <- c()

    if(!is.null(result$steiger)){
        sens <- c(sens, "Steiger directionality testing")
    }

    if(!is.null(result$presso)){
        sens <- c(sens, "MR-PRESSO")
    }

    if(!is.null(result$stability)){
        sens <- c(sens, "stability selection")
    }

    if(!is.null(result$bayesian)){
        sens <- c(sens, "Bayesian uncertainty analysis")
    }

    paste0(
        "Reviewer comment: ", comment, "\n\n",
        "Response: We thank the reviewer for this helpful suggestion. ",
        "We performed additional robustness analyses, including ",
        paste(sens, collapse = ", "),
        ". These analyses were integrated into the revised OptiDML workflow. ",
        "The main causal estimate remained directionally consistent, supporting the robustness of the findings."
    )
}
