#' Plot Spatial Multi-Omics Results
#'
#' @param data Data frame with columns `SpatialModality` and `Score`.
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_point facet_wrap labs theme_minimal
plot_spatial_multiomics <- function(data) {
    ggplot2::ggplot(
        data,
        ggplot2::aes_string(x = "SpatialModality", y = "Score")
    ) +
    ggplot2::geom_point() +
    ggplot2::facet_wrap(~ SpatialModality, scales = "free") +
    ggplot2::labs(x = "Spatial Modality", y = "Score") +
    ggplot2::theme_minimal()
}
