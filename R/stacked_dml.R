#' Stacked Ensemble Prediction
#'
#' Generate weighted ensemble predictions
#' from multiple learners.
#'
#' @param learners List of learners
#' @param train_data Training data
#' @param test_data Test data
#' @importFrom stats predict
#'
#' @return Numeric prediction vector
#'
#' @export

stack_predict <- function(

    learners,
    train_data,
    test_data

){

    pred_mat <- matrix(

        NA,
        nrow=nrow(test_data),
        ncol=length(learners)

    )

    mse <- numeric(
        length(learners)
    )

    y <- train_data$y

    for(i in seq_along(learners)){

        learner <- learners[[i]]

        task <-

            mlr3::TaskRegr$new(

                id="train",

                backend=train_data,

                target="y"

            )

        learner$train(task)

        pred <-

            learner$

            predict_newdata(

                test_data

            )$response

        pred_mat[,i] <- pred

        mse[i] <-

            mean(

                (y-predict(

                    learner,
                    task

                )$response)^2,

                na.rm=TRUE

            )

    }

    weights <-

        (1/mse)/
        sum(1/mse)

    ensemble_pred <-

        pred_mat %*%
        weights

    list(

        prediction=

            as.numeric(
                ensemble_pred
            ),

        weights=

            weights

    )

}
