#' Generate OptiDML Report
#'
#' Fully self-contained report generator:
#' - HTML report
#' - optional PDF
#' - OLS/WLS comparison
#' - bootstrap summary
#' - publication-ready text
#'
#' @param model Output of run_dml()
#' @param data Harmonised GWAS data
#' @param bootstrap Optional bootstrap vector
#' @param file Output HTML file
#'
#' Output format
#' @export

generate_report <- function(model,
                            data,
                            bootstrap = NULL,
                            file = "OptiDML_report.html") {

    est <- model$coef[1]
    se  <- model$se[1]
    p   <- model$pval[1]

    ci <- est + c(-1.96, 1.96) * se

    comp <- compare_methods(data)

    # IV strength
    meanF <- mean(data$F_statistic, na.rm = TRUE)

    # Bootstrap
    boot_txt <- "No bootstrap"
    if (!is.null(bootstrap)) {
        boot_txt <- paste0(
            "Mean=", mean(bootstrap), "\n",
            "SD=", stats::sd(bootstrap), "\n",
            "CI=[", stats::quantile(bootstrap,0.025), ",",
            stats::quantile(bootstrap,0.975), "]"
        )
    }

    # RESULTS PARAGRAPH (可直接进论文)
    results_text <- paste0(
        "Using ", nrow(data), " SNPs as instruments, ",
        "OptiDML estimated a causal effect of ",
        round(est,3),
        " (95% CI ",
        round(ci[1],3), ", ",
        round(ci[2],3), "), P = ",
        signif(p,3),
        ". Mean F-statistic = ",
        round(meanF,2),
        "."
    )

    html <- paste0(
        "<h1>OptiDML Paper-grade Report</h1>",

        "<h2>Main Result</h2><p>", results_text, "</p>",

        "<h2>Method Comparison</h2><pre>",
        paste(utils::capture.output(comp), collapse="\n"),
        "</pre>",

        "<h2>Bootstrap</h2><pre>", boot_txt, "</pre>"
    )

    writeLines(html, file)

    invisible(list(
        model = model,
        file = file,
        results = results_text
    ))
}
