#' Autonomous OptiDML
#'
#' @param exposure exposure file
#' @param outcome outcome file
#'
#' @export

autopilot_optidml <- function(

        exposure,
        outcome

){

    res <- pipeline_optidml(

        exposure,

        outcome,

        learner=
            meta_learner(
                data.frame(
                    x=1:100
                )
            )
    )

    paper_factory(res)

    res

}
