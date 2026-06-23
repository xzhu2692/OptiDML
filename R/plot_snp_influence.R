#' Plot SNP Influence
#'
#' @param data Data frame with columns `SNP` and `Influence`.
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_point labs
plot_snp_influence <- function(data) {
    ggplot2::ggplot(
        data,
        ggplot2::aes_string(x = "SNP", y = "Influence")
    ) +
    ggplot2::geom_point() +
    ggplot2::labs(x = "SNP", y = "Influence")
}
