#' Plot SHAP Importance
#'
#' Create a bar plot of SHAP feature importance.
#'
#' @param shap_data Data frame with columns `Feature` and `SHAP` (from `shap_importance()`).
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col coord_flip labs theme_minimal
plot_shap <- function(shap_data) {
    ggplot2::ggplot(
        shap_data,
        ggplot2::aes_string(x = "Feature", y = "SHAP")
    ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(x = "Feature", y = "SHAP Value") +
    ggplot2::theme_minimal()
}
