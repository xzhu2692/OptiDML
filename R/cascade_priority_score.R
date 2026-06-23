#' Cascade priority score
#'
#' @param data Cascade result table.
#'
#' @return Scored table.
#' @export

cascade_priority_score <- function(data){

    score_col <-
        grep(
            "Effect",
            names(data),
            value = TRUE
        )[1]

    data$PriorityScore <-
        abs(
            data[[score_col]]
        )

    data[
        order(
            -data$PriorityScore
        ),
    ]
}
