#' Plot top mediators
#'
#' @param data Mediation scan results with columns `Mediator` and `IndirectEffect`.
#' @param top_n Number of top mediators to display.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col coord_flip theme_bw labs
plot_top_mediators <- function(
    data,
    top_n = 20
) {

    # 按间接效应绝对值降序排列，取前 top_n
    data <- utils::head(
        data[order(-abs(data$IndirectEffect)), ],
        top_n
    )

    # 按 IndirectEffect 排序并转换为因子，确保从低到高显示
    data <- data[order(data$IndirectEffect), ]
    data$Mediator <- factor(data$Mediator, levels = data$Mediator)

    ggplot2::ggplot(
        data,
        ggplot2::aes_string(
            x = "Mediator",
            y = "IndirectEffect"
        )
    ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        title = "Top mediators",
        x = "Mediator",
        y = "Indirect effect"
    )
}
