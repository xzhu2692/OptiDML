#' Demo basic OptiDML workflow
#'
#' @return A list containing the example data, fitted model, and extracted results.
#' @export
demo_basic_workflow <- function() {

    dat <- example_harmonised_data(100)

    fit <- run_dml(dat)

    # 直接使用 fit 的字段，避免调用不存在的 extract_results()
    results <- list(
        estimate = fit$estimate,
        se       = fit$se,
        p        = fit$p,
        ci_lower = fit$ci_lower,
        ci_upper = fit$ci_upper
    )

    list(
        data    = dat,
        model   = fit,
        results = results
    )
}
