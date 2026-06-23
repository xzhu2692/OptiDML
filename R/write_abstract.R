#' Write manuscript abstract
#'
#' @param result OptiDML result.
#' @param word_limit Approximate word limit.
#'
#' @return Character.
#' @export

write_abstract <- function(
    result,
    word_limit = 250
){

    est <- result$model$estimate
    se <- result$model$se

    paste0(
        "Background: Mendelian randomization provides a genetic framework ",
        "for causal inference, but conventional workflows often lack flexible ",
        "machine-learning integration and automated uncertainty assessment. ",
        "Methods: We developed OptiDML, an integrated framework combining ",
        "instrument selection, harmonization, classical MR estimators, double ",
        "machine learning, ensemble learning, Bayesian uncertainty estimation, ",
        "sensitivity analyses, and automated reporting. ",
        "Results: In the analyzed dataset, OptiDML estimated a causal effect of ",
        round(est, 4),
        " with standard error ",
        round(se, 4),
        ". Robustness modules supported systematic evaluation of model stability, ",
        "directionality, pleiotropy, and uncertainty. ",
        "Conclusion: OptiDML provides an extensible platform for scalable, ",
        "uncertainty-aware causal discovery across genetic, multi-omics, spatial, ",
        "and translational applications."
    )
}
