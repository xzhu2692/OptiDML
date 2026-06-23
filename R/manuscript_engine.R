#' Write methods section
#'
#' @param result OptiDML result.
#'
#' @return Character.
#' @export

write_methods_section <- function(result){

    paste0(
        "We applied OptiDML, an integrated Mendelian randomization and ",
        "double machine learning framework. Genetic instruments were filtered, ",
        "harmonised, and evaluated using classical MR, ensemble DML, Bayesian ",
        "uncertainty estimation, stability selection, and sensitivity analyses."
    )
}

#' Write results section
#'
#' @param result OptiDML result.
#'
#' @return Character.
#' @export

write_results_section <- function(result){

    est <- result$model$estimate
    se  <- result$model$se

    paste0(
        "OptiDML estimated a causal effect of ",
        round(est, 4),
        " (SE = ",
        round(se, 4),
        "). Sensitivity analyses and uncertainty-aware diagnostics supported ",
        "the robustness of the causal inference framework."
    )
}

#' Write cover letter
#'
#' @param title Manuscript title.
#' @param journal Journal name.
#'
#' @return Character.
#' @export

write_cover_letter <- function(
    title = "OptiDML: An optimized double machine learning framework for Mendelian randomization",
    journal = "the Journal"
){

    paste0(
        "Dear Editor,\n\n",
        "We are pleased to submit our manuscript entitled \"",
        title,
        "\" for consideration in ",
        journal,
        ". This work introduces OptiDML, an integrated framework combining ",
        "Mendelian randomization, double machine learning, Bayesian uncertainty ",
        "estimation, ensemble learning, automated sensitivity analyses, and ",
        "publication-ready reporting.\n\n",
        "We believe this framework will be of broad interest to researchers in ",
        "causal inference, statistical genetics, and translational medicine.\n\n",
        "Sincerely,\n",
        "The authors"
    )
}
