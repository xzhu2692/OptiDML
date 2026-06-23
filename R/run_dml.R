#' Run OptiDML
#'
#' Double Machine Learning estimator for Mendelian Randomization.
#'
#' @param data Harmonised GWAS dataset.
#' @param n_folds Number of folds for cross-fitting.
#' @param learner Machine learning learner. Supports `"ranger"`, `"glmnet"`, 
#'   `"xgboost"`, `"ensemble"`, or `"auto"`. If `"auto"`, the learner is 
#'   automatically selected based on data characteristics (small sample → ranger, 
#'   high dimensional → glmnet, normal → ensemble). Ignored when `ensemble = TRUE`.
#' @param ensemble Logical, whether to use ensemble learning. If `TRUE`, `learner` 
#'   is ignored and an ensemble learner is constructed via `ensemble_learner()`.
#'
#' @return An OptiDML result object of class `optidml_result`.
#' @export
run_dml <- function(data, n_folds = 5, learner = "ranger", ensemble = FALSE) {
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

    # 选择学习器
    if (!ensemble) {
        if (learner == "auto") {
            learner <- auto_select_learner(dml_data)
        }
        ml <- select_learner(learner)
    } else {
        ml <- ensemble_learner()
        message("Running stacked ensemble DML...")
    }

    # 处理返回的列表：如果 ml 是列表，则取出前两个元素分别用于 ml_l 和 ml_m
    if (is.list(ml)) {
        if (length(ml) >= 2) {
            ml_l <- ml[[1]]
            ml_m <- ml[[2]]
        } else {
            ml_l <- ml[[1]]
            ml_m <- ml_l
        }
    } else {
        ml_l <- ml
        ml_m <- ml
    }

    # 构建 DoubleML 数据对象
    obj <- DoubleML::DoubleMLData$new(
        data   = dml_data,
        y_col  = "y",
        d_cols = "d",
        x_cols = c("se", "af", "F", "z", "absb", "logF")
    )

    # 拟合模型，分别传入 ml_l 和 ml_m
    model <- DoubleML::DoubleMLPLR$new(
        data    = obj,
        ml_l    = ml_l,
        ml_m    = ml_m,
        n_folds = n_folds
    )
    model$fit(store_models = TRUE)

    # 构造返回对象
    new_optidml_result(

estimate=model$coef[1],

se=model$se[1],

ci_lower=
model$coef[1]-1.96*model$se[1],

ci_upper=
model$coef[1]+1.96*model$se[1],

p=model$pval[1],

learner=learner,

metadata=list(

n=nrow(dml_data),
n_folds=n_folds

)

)
}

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
