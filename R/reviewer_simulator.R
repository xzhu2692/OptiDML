#' Reviewer simulator
#'
#' @param result OptiDML result.
#'
#' @return Data frame of likely reviewer questions.
#' @export

reviewer_simulator <- function(result){

    data.frame(
        Topic = c(
            "Weak instruments",
            "Horizontal pleiotropy",
            "Model robustness",
            "Multiple testing",
            "Reproducibility"
        ),
        LikelyComment = c(
            "Please clarify instrument strength and F-statistics.",
            "Please provide additional pleiotropy sensitivity analyses.",
            "Please justify the choice of machine-learning learners.",
            "Please describe the multiple-testing correction strategy.",
            "Please provide code, data availability, and reproducibility details."
        ),
        SuggestedResponse = c(
            "Add IV diagnostics and weak-instrument sensitivity analysis.",
            "Report MR-Egger, MR-PRESSO, Steiger, and leave-one-out analyses.",
            "Report ensemble DML, benchmark validation, and stability selection.",
            "Report BH-FDR or Bonferroni depending on hypothesis structure.",
            "Provide GitHub repository, session information, and release bundle."
        )
    )
}
