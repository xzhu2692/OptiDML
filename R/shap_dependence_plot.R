#' SHAP Dependence Plot
#'
#' @param shap_data Data frame with columns `x` and `y`.
#' @return ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_point geom_smooth labs theme_minimal
shap_dependence_plot <- function(shap_data) {
    ggplot2::ggplot(
        shap_data,
        ggplot2::aes_string(x = "x", y = "y")
    ) +
    ggplot2::geom_point() +
    ggplot2::geom_smooth(method = "loess") +
    ggplot2::labs(x = "Feature Value", y = "SHAP Value") +
    ggplot2::theme_minimal()
}
