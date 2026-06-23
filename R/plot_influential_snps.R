#' Plot influential SNPs
#'
#' @param influence Influence table with columns `SNP` and `CookD`.
#' @param top_n Number of top SNPs to display.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col coord_flip theme_bw labs
plot_influential_snps <- function(
    influence,
    top_n = 20
) {

    influence <- utils::head(influence, top_n)

    # 按 CookD 排序并转换为因子
    influence <- influence[order(influence$CookD), ]
    influence$SNP <- factor(influence$SNP, levels = influence$SNP)

    ggplot2::ggplot(
        influence,
        ggplot2::aes_string(
            x = "SNP",
            y = "CookD"
        )
    ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        title = "Influential SNPs",
        x = "SNP",
        y = "Cook's distance"
    )
}
