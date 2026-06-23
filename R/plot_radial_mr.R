#' Plot radial MR
#'
#' @param radial_data Radial data with columns `bx` and `by`.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_point geom_smooth theme_bw labs
plot_radial_mr <- function(radial_data) {

    ggplot2::ggplot(
        radial_data,
        ggplot2::aes_string(
            x = "bx",
            y = "by"
        )
    ) +
    ggplot2::geom_point() +
    ggplot2::geom_smooth(
        method = "lm",
        se = FALSE
    ) +
    ggplot2::theme_bw() +
    ggplot2::labs(
        title = "Radial MR plot",
        x = "bx",
        y = "by"
    )
}
