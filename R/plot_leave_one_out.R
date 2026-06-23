#' Plot leave-one-out analysis
#'
#' @param loo Leave-one-out table with columns `Removed` and `Estimate`.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_point coord_flip theme_bw labs
plot_leave_one_out <- function(loo) {

    # 按 Estimate 排序并转换为因子
    loo <- loo[order(loo$Estimate), ]
    loo$Removed <- factor(loo$Removed, levels = loo$Removed)

    ggplot2::ggplot(
        loo,
        ggplot2::aes_string(
            x = "Removed",
            y = "Estimate"
        )
    ) +
    ggplot2::geom_point() +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Removed SNP",
        y = "Estimate",
        title = "Leave-one-out sensitivity"
    )
}
