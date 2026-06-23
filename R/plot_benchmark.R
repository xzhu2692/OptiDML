#' Plot benchmark
#'
#' @param x benchmark output
#'
#' @return ggplot
#' @export

plot_benchmark <- function(x){

ggplot2::ggplot(

x,

ggplot2::aes(

Method,

Estimate

)

)+

ggplot2::geom_boxplot()+

ggplot2::theme_bw()+

ggplot2::coord_flip()

}
