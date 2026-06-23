#' Plot Spatial Causal Map
#'
#' @param data Data frame containing columns `Region` and `CausalScore`.
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_tile scale_fill_gradient labs theme_minimal
plot_spatial_causal_map <- function(data) {
    ggplot2::ggplot(
        data,
        ggplot2::aes_string(x = "Region", y = "CausalScore")
    ) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradient(low = "white", high = "red") +
    ggplot2::labs(x = "Region", y = "Causal Score") +
    ggplot2::theme_minimal()
}
