#' Plot F statistic distribution
#'
#' @param data Harmonised data (must contain `F_statistic` column).
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_histogram theme_bw labs
plot_f_distribution <- function(data){

    if (!"F_statistic" %in% names(data)) {
        data <- calculate_f_statistics(data)
    }

    ggplot2::ggplot(
        data,
        ggplot2::aes_string(
            x = "F_statistic"
        )
    ) +
    ggplot2::geom_histogram(
        bins = 30
    ) +
    ggplot2::theme_bw() +
    ggplot2::labs(
        title = "Instrument Strength Distribution",
        x = "F statistic",
        y = "Count"
    )
}
