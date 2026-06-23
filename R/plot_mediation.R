#' Plot mediation effects
#'
#' @param fit Output from mediation_effect().
#' @param mediator_name Mediator name.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col theme_bw labs
plot_mediation <- function(
    fit,
    mediator_name = "Mediator"
) {

    df <- data.frame(
        Effect = c("Indirect", "Direct"),
        Estimate = c(fit$indirect, fit$direct)
    )

    ggplot2::ggplot(
        df,
        ggplot2::aes_string(
            x = "Effect",
            y = "Estimate"
        )
    ) +
    ggplot2::geom_col() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Effect type",
        y = "Estimate",
        title = paste("Mediation analysis:", mediator_name)
    )
}
