#' SNP Influence Heatmap
#'
#' @param influence_matrix Matrix of SNP influences.
#' @return ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_tile scale_fill_gradient labs theme_minimal
#' @importFrom reshape2 melt
snp_influence_heatmap <- function(influence_matrix) {
    melted <- reshape2::melt(influence_matrix)
    ggplot2::ggplot(
        melted,
        ggplot2::aes_string(x = "Var1", y = "Var2", fill = "value")
    ) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradient(low = "white", high = "steelblue") +
    ggplot2::labs(x = "SNP", y = "SNP", fill = "Influence") +
    ggplot2::theme_minimal()
}
