#' Demo clinical prioritization
#'
#' @return Clinical trial prioritization object.
#' @export

demo_clinical_prioritization <- function(){

    targets <- data.frame(
        target = paste0("Gene", 1:5),
        estimate = stats::rnorm(5),
        p = stats::runif(5, 1e-5, 0.05)
    )

    drugs <- data.frame(
        drug = paste0("Drug", 1:5),
        target = paste0("Gene", 1:5),
        action = c("inhibitor", "agonist", "antagonist", "activator", "inhibitor")
    )

    rep <- therapeutic_repurposing_engine(
        targets,
        drugs
    )

    clinical_trial_engine(rep)
}
