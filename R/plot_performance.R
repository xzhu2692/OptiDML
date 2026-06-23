#' Plot performance benchmark
#'
#' @param x Performance benchmark table with columns `N` and `RuntimeSeconds`.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_line geom_point theme_bw labs
plot_performance <- function(x) {

    ggplot2::ggplot(
        x,
        ggplot2::aes_string(
            x = "N",
            y = "RuntimeSeconds"
        )
    ) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Number of instruments",
        y = "Runtime seconds",
        title = "OptiDML runtime benchmark"
    )
}
