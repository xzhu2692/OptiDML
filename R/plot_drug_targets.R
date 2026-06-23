#' Plot drug target prioritization
#'
#' @param targets Prioritized target table with columns `target` and `PriorityScore`.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col coord_flip theme_bw labs
plot_drug_targets <- function(targets) {

    # 按优先级排序并转换为有序因子
    targets <- targets[order(targets$PriorityScore), ]
    targets$target <- factor(targets$target, levels = targets$target)

    ggplot2::ggplot(
        targets,
        ggplot2::aes_string(
            x = "target",
            y = "PriorityScore"
        )
    ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = "Target",
        y = "Priority score",
        title = "Candidate drug target prioritization"
    )
}
