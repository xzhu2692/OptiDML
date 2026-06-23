#' Causal mediation DML
#'
#' Estimate total, direct, indirect and mediated proportion.
#'
#' @param exposure_outcome Harmonised exposure-outcome data.
#' @param exposure_mediator Harmonised exposure-mediator data.
#' @param mediator_outcome Harmonised mediator-outcome data.
#' @param learner Learner.
#'
#' @return List.
#' @export

causal_mediation_dml <- function(
    exposure_outcome,
    exposure_mediator,
    mediator_outcome,
    learner = "ranger"
){

    total <- run_dml(
        exposure_outcome,
        learner = learner
    )

    a_path <- run_dml(
        exposure_mediator,
        learner = learner
    )

    b_path <- run_dml(
        mediator_outcome,
        learner = learner
    )

    indirect <- a_path$estimate * b_path$estimate

    direct <- total$estimate - indirect

    prop <- ifelse(
        total$estimate == 0,
        NA_real_,
        indirect / total$estimate
    )

    list(
        total_effect = total$estimate,
        direct_effect = direct,
        indirect_effect = indirect,
        mediated_proportion = prop,
        models = list(
            total = total,
            a_path = a_path,
            b_path = b_path
        )
    )
}
