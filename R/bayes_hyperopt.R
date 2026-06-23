#' Bayesian hyperparameter optimization
#'
#' @param learner learner
#' @return optimized parameters
#' @importFrom stats runif
#'
#' @export

bayes_hyperopt <- function(

    learner="ranger"

){

    if(

        learner=="ranger"

    ){

        return(

            list(

                num.trees=

                sample(
                    c(
                        200,
                        500,
                        1000
                    ),
                    1
                ),

                mtry=

                sample(
                    2:6,
                    1
                )

            )

        )

    }

    if(

        learner=="xgboost"

    ){

        return(

            list(

                max_depth=

                sample(
                    2:8,
                    1
                ),

                eta=

                runif(
                    1,
                    .01,
                    .3
                )

            )

        )

    }

    NULL

}
