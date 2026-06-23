#' Plot Validation Results
#'
#' @param validation_data Data frame with columns `Simulation` and `Bias`.
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_point geom_abline labs theme_minimal
plot_validation <- function(validation_data) {
    ggplot2::ggplot(
        validation_data,
        ggplot2::aes_string(x = "Simulation", y = "Bias")
    ) +
    ggplot2::geom_point() +
    ggplot2::geom_abline(slope = 0, intercept = 0, linetype = "dashed") +
    ggplot2::labs(x = "Simulated True Effect", y = "Estimation Bias") +
    ggplot2::theme_minimal()
}
