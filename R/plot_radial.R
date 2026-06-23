#' Radial MR Plot
#'
#' @param data Harmonized data
#'
#' @return ggplot object
#'
#' @export

plot_radial <- function(data){

    bx <- data$beta.exposure
    by <- data$beta.outcome

    plot_df <- data.frame(

        bx=bx,

        by=by

    )

    ggplot2::ggplot(

        plot_df,

        ggplot2::aes(
            x=bx,
            y=by
        )

    )+

    ggplot2::geom_point()+

    ggplot2::geom_smooth(
        method="lm",
        se=FALSE
    )+

    ggplot2::theme_bw()

}
