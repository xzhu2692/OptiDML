#' Plot Multimodal Integration Results
#'
#' @param data Data frame with columns `Modality` and `Score` (and optionally others).
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col coord_flip labs theme_minimal
plot_multimodal <- function(data) {
    ggplot2::ggplot(
        data,
        ggplot2::aes_string(x = "Modality", y = "Score")
    ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(x = "Modality", y = "Score") +
    ggplot2::theme_minimal()
}
