#' Plot disease causal atlas
#'
#' @param atlas Disease causal atlas object containing `screen` component.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_tile theme_bw labs theme element_text
plot_disease_causal_atlas <- function(atlas) {

    x <- atlas$screen

    ggplot2::ggplot(
        x,
        ggplot2::aes_string(
            x = "Outcome",
            y = "Exposure",
            fill = "Estimate"
        )
    ) +
    ggplot2::geom_tile() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Disease outcome",
        y = "Exposure",
        fill = "Causal estimate",
        title = "Disease causal atlas"
    ) +
    ggplot2::theme(
        axis.text.x = ggplot2::element_text(
            angle = 45,
            hjust = 1
        )
    )
}
