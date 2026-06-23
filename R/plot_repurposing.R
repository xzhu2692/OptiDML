#' Plot therapeutic repurposing results
#'
#' @param x Repurposing ranked table with columns `drug` and `RepurposingScore`.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col coord_flip theme_bw labs
plot_repurposing <- function(x) {

    # 按 RepurposingScore 排序并转换为有序因子
    x <- x[order(x$RepurposingScore), ]
    x$drug <- factor(x$drug, levels = x$drug)

    ggplot2::ggplot(
        x,
        ggplot2::aes_string(
            x = "drug",
            y = "RepurposingScore"
        )
    ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Drug",
        y = "Repurposing score",
        title = "Therapeutic repurposing prioritization"
    )
}
