#' Nature Compositor
#'
#' Generate Nature-style figures for the manuscript.
#'
#' @param result The analysis result list from `pipeline_optidml()`.
#' @param output_dir Directory where figures will be saved. If `NULL`, figures are not saved.
#'
#' @return Invisibly returns a list of ggplot objects.
#' @export
#' @importFrom ggplot2 ggsave
nature_compositor <- function(result, output_dir = NULL) {
    
    # 假设我们生成一些图表
    p1 <- ggplot2::ggplot(result$importance, ggplot2::aes_string(x = "Feature", y = "SHAP")) +
          ggplot2::geom_col() +
          ggplot2::coord_flip() +
          ggplot2::labs(title = "Feature Importance")
    
    p2 <- ggplot2::ggplot(result$comparison, ggplot2::aes_string(x = "Method", y = "Estimate")) +
          ggplot2::geom_pointrange(ggplot2::aes(ymin = Lower, ymax = Upper)) +
          ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
          ggplot2::labs(title = "Comparison of MR Methods")
    
    # 保存图表（如果指定了输出目录）
    if (!is.null(output_dir)) {
        dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
        ggplot2::ggsave(file.path(output_dir, "figure1_importance.png"), p1, width = 6, height = 4)
        ggplot2::ggsave(file.path(output_dir, "figure2_comparison.png"), p2, width = 6, height = 4)
        message("Figures saved to: ", output_dir)
    }
    
    invisible(list(importance_plot = p1, comparison_plot = p2))
}
