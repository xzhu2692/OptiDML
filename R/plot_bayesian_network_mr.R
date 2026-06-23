#' Plot Bayesian network MR
#'
#' @param x Bayesian network MR table with columns `from`, `to`, `posterior_mean`,
#'   `posterior_lower`, `posterior_upper`.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_point geom_errorbar coord_flip theme_bw labs
plot_bayesian_network_mr <- function(x) {

    x$Edge <- paste(x$from, "->", x$to)

    # 按 posterior_mean 排序并转换为因子
    x <- x[order(x$posterior_mean), ]
    x$Edge <- factor(x$Edge, levels = x$Edge)

    ggplot2::ggplot(
        x,
        ggplot2::aes_string(
            x = "Edge",
            y = "posterior_mean"
        )
    ) +
    ggplot2::geom_point() +
    ggplot2::geom_errorbar(
        ggplot2::aes_string(
            ymin = "posterior_lower",
            ymax = "posterior_upper"
        ),
        width = 0.15
    ) +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Causal edge",
        y = "Posterior causal effect",
        title = "Bayesian Network MR"
    )
}
