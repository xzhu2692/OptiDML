#' Funnel Plot
#'
#' Visualize horizontal pleiotropy
#'
#' @param data Harmonised data
#'
#' @return ggplot
#' @export

funnel_plot <- function(data){

ratio <-
data$beta.outcome/
data$beta.exposure

se <-
data$se.outcome

ggplot2::ggplot(

data.frame(

ratio=ratio,
se=se

),

ggplot2::aes(

x=ratio,
y=1/se

)

)+

ggplot2::geom_point()+

ggplot2::scale_y_reverse()

}
