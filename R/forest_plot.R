#' Forest Plot for MR and DML Estimates
#'
#' Visualize causal effect estimates from
#' MR and OptiDML methods.
#'
#' @param results Output from compare_all_methods().
#'
#' @return A ggplot object.
#'
#' @export

forest_plot <- function(results){

  ggplot2::ggplot(
    results,
    ggplot2::aes(
      x = Estimate,
      y = stats::reorder(Method, Estimate)
    )
  ) +

    ggplot2::geom_point(size = 3) +

    ggplot2::geom_errorbarh(
      ggplot2::aes(
        xmin = Lower,
        xmax = Upper
      ),
      height = 0.2
    ) +

    ggplot2::geom_vline(
      xintercept = 0,
      linetype = 2
    ) +

    ggplot2::labs(
      x = "Causal Effect",
      y = "",
      title = "Comparison of MR and DML Estimates"
    ) +

    ggplot2::theme_bw()
}
