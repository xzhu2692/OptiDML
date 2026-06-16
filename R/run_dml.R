#' Run OptiDML
#'
#' Double Machine Learning estimator for Mendelian Randomization.
#'
#' @param data Harmonised GWAS dataset.
#' @param n_folds Number of folds.
#' @param learner Machine learning learner.
#'
#' @return An OptiDML result object.
#'
#' @export

run_dml <- function(data, n_folds = 5, learner = "ranger") {
    data <- create_features(data)
    dml_data <- data.frame(
        y    = data$beta.outcome,
        d    = data$beta.exposure,
        se   = data$se.exposure,
        af   = data$af.exposure,
        F    = data$F_statistic,
        z    = data$z_exposure,
        absb = data$abs_beta_exposure,
        logF = data$logF
    ) |> stats::na.omit()

    ml  <- select_learner(learner)           # 已有这个函数
    obj <- DoubleML::DoubleMLData$new(
        data   = dml_data,
        y_col  = "y",
        d_cols = "d",
        x_cols = c("se","af","F","z","absb","logF")
    )
    model <- DoubleML::DoubleMLPLR$new(
        data   = obj,
        ml_l   = ml,
        ml_m   = ml,
        n_folds = n_folds
    )
    model$fit(store_models = TRUE)

    structure(
        list(
            # ── 标准化接口（下游函数只依赖这些）──
            estimate = model$coef[1],
            se       = model$se[1],
            p        = model$pval[1],
            ci_lower = model$coef[1] - 1.96 * model$se[1],
            ci_upper = model$coef[1] + 1.96 * model$se[1],
            n        = nrow(dml_data),
            learner  = learner,
            n_folds  = n_folds,
            # ── 原始对象（高级用户 / diagnostics 用）──
            model    = model,
            data     = dml_data
        ),
        class = "optidml_result"
    )
}

# 顺手加 print 方法
#' Print OptiDML Result
#'
#' @param x OptiDML result object.
#' @param ... Additional arguments.
#'
#' @export

print.optidml_result <- function(x, ...) {
    cat(sprintf(
        "OptiDML estimate: %.4f (SE: %.4f, P: %.3g)\n95%% CI: [%.4f, %.4f]  n = %d\n",
        x$estimate, x$se, x$p, x$ci_lower, x$ci_upper, x$n
    ))
    invisible(x)
}
