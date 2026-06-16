#' Plot Leave-One-Out
#'
#' @param x Leave-one-out results (data frame with columns 'Removed' and 'Estimate').
#'
#' @return A ggplot object.
#'
#' @export
plot_leave_one_out <- function(x) {
    ggplot2::ggplot(
        x,
        ggplot2::aes_string(x = "Removed", y = "Estimate")
    ) +
    ggplot2::geom_point() +
    ggplot2::coord_flip()
}
