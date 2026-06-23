#' Plot multivariable MR estimates
#'
#' @param fit Output from mvmr_ivw().
#' @param exposure_names Optional exposure names.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_point geom_errorbar coord_flip theme_bw labs
plot_mvmr <- function(
    fit,
    exposure_names = NULL
) {

    df <- mvmr_summary(fit)

    if (!is.null(exposure_names)) {
        if (length(exposure_names) != nrow(df)) {
            stop(
                "exposure_names must have the same length as the number of estimates.",
                call. = FALSE
            )
        }
        df$Exposure <- exposure_names
    } else {
        df$Exposure <- paste0("Exposure ", df$Exposure)
    }

    df$Lower <- df$Estimate - 1.96 * df$SE
    df$Upper <- df$Estimate + 1.96 * df$SE

    # 按 Estimate 排序并转换为因子
    df <- df[order(df$Estimate), ]
    df$Exposure <- factor(df$Exposure, levels = df$Exposure)

    ggplot2::ggplot(
        df,
        ggplot2::aes_string(
            x = "Exposure",
            y = "Estimate"
        )
    ) +
    ggplot2::geom_point() +
    ggplot2::geom_errorbar(
        ggplot2::aes_string(
            ymin = "Lower",
            ymax = "Upper"
        ),
        width = 0.15
    ) +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Exposure",
        y = "Direct causal estimate",
        title = "Multivariable MR estimates"
    )
}
