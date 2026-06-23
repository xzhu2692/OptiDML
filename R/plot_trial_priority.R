#' Plot clinical trial priority
#'
#' @param x Translational priority table with columns `drug` and `TranslationalScore`.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col coord_flip theme_bw labs
plot_trial_priority <- function(x) {

    # 按分数排序并转换为有序因子
    x <- x[order(x$TranslationalScore), ]
    x$drug <- factor(x$drug, levels = x$drug)

    ggplot2::ggplot(
        x,
        ggplot2::aes_string(
            x = "drug",
            y = "TranslationalScore"
        )
    ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Drug",
        y = "Translational score",
        title = "Clinical trial prioritization"
    )
}
