#' Plot Confidence Scores
#'
#' @param data Data frame with columns `Score` (confidence score) and any other aesthetic columns.
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_histogram labs
plot_confidence <- function(data) {
    ggplot2::ggplot(
        data,
        ggplot2::aes_string(x = "Score")
    ) +
    ggplot2::geom_histogram(bins = 30, fill = "steelblue", color = "white") +
    ggplot2::labs(x = "Confidence Score", y = "Count")
}
