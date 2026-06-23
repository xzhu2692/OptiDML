#' Plot cascade scan results
#'
#' @param data Cascade scan result table.
#' @param top_n Number of cascades to show.
#' @param effect_col Optional effect column name. If not provided, automatically
#'   detected from column names.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 ggplot aes_string geom_col coord_flip theme_bw labs
plot_cascade_scan <- function(
    data,
    top_n = 20,
    effect_col = NULL
) {

    if (is.null(effect_col)) {
        effect_col <- grep(
            "Effect$|CascadeEffect|IndirectEffect",
            names(data),
            value = TRUE
        )[1]
    }

    if (is.na(effect_col) || length(effect_col) == 0) {
        stop(
            "No effect column found. Please provide effect_col.",
            call. = FALSE
        )
    }

    # 如果缺少 PriorityScore，则调用 cascade_priority_score
    # 注意：假设 cascade_priority_score 仅接受 data 参数，内部自动识别效果列
    if (!"PriorityScore" %in% names(data)) {
        data <- cascade_priority_score(data)   # 移除了 effect_col 参数
    }

    # 确定用于标签的列
    label_col <- if ("Mediator" %in% names(data)) {
        "Mediator"
    } else if ("CellType" %in% names(data)) {
        "CellType"
    } else if ("Region" %in% names(data)) {
        "Region"
    } else {
        names(data)[1]
    }

    # 取 top_n 行
    data <- utils::head(data, top_n)

    # 按 PriorityScore 排序并转换为因子
    data <- data[order(data$PriorityScore), ]
    data[[label_col]] <- factor(data[[label_col]], levels = data[[label_col]])

    ggplot2::ggplot(
        data,
        ggplot2::aes_string(
            x = label_col,
            y = "PriorityScore"
        )
    ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::theme_bw() +
    ggplot2::labs(
        x = label_col,
        y = "Priority score",
        title = "Cascade scan priority ranking"
    )
}
