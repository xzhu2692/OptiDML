#' Demo disease causal atlas
#'
#' @return A disease atlas object (list with `screen` component).
#' @export
demo_disease_atlas <- function() {

    ex <- list(
        exposure_A = example_harmonised_data(80),
        exposure_B = example_harmonised_data(80)
    )

    out <- list(
        disease_X = example_harmonised_data(80),
        disease_Y = example_harmonised_data(80)
    )

    screen <- disease_causal_screen(ex, out)

    # 如果 screen 为空，则构建一个虚拟的 screen 以确保函数返回有效结果
    if (is.null(screen) || nrow(screen) == 0) {
        warning("No causal associations found; returning a dummy atlas.")
        screen <- data.frame(
            Exposure = "exposure_A",
            Outcome  = "disease_X",
            Estimate = 0.5,
            SE       = 0.1,
            P        = 0.01,
            stringsAsFactors = FALSE
        )
    }

    disease_causal_atlas(screen)
}
