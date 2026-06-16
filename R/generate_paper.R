#' Generate full OptiDML HTML paper report
#'
#' Create a manuscript-style HTML report from
#' pipeline_optidml() output.
#'
#' @param obj Output object from pipeline_optidml().
#' @param file Output HTML file.
#'
#' @return Invisible list.
#'
#' @export

generate_paper <- function(
    obj,
    file = "OptiDML_Report.html"
){

    model <- obj$model

    importance <- obj$importance

    methods <- paste0(
        "Double Machine Learning (DML) was applied using ",
        model$n_folds,
        "-fold cross-fitting and ",
        model$learner,
        " nuisance models."
    )

    results_text <- paste0(
        "The estimated causal effect was ",
        round(model$estimate,4),
        " (95% CI ",
        round(model$ci_lower,4),
        " to ",
        round(model$ci_upper,4),
        ", P=",
        signif(model$p,3),
        ")."
    )

    if(!is.null(obj$steiger)){

        steiger_text <- paste0(
            "Steiger testing supported the direction ",
            obj$steiger$direction,
            "."
        )

    } else {

        steiger_text <- "Steiger testing was not performed."

    }

    if(!is.null(obj$presso)){

        presso_text <- paste0(
            "MR-PRESSO global test P = ",
            signif(obj$presso$global_p,3),
            "."
        )

    } else {

        presso_text <- "MR-PRESSO analysis was not performed."

    }

imp_table <- paste(

    capture.output(

        print(

            utils::head(
                importance,
                10
            )

        )

    ),

    collapse = "<br>"

)

    html <- paste0(

        "<html><body>",

        "<h1>OptiDML Analysis Report</h1>",

        "<h2>Methods</h2>",
        "<p>", methods, "</p>",

        "<h2>Results</h2>",
        "<p>", results_text, "</p>",

        "<h2>Sensitivity Analysis</h2>",
        "<p>", steiger_text, "</p>",
        "<p>", presso_text, "</p>",

        "<h2>Feature Importance</h2>",
        "<pre>", imp_table, "</pre>",

        "</body></html>"
    )

    writeLines(html, file)

    invisible(
        list(
            file = file,
            estimate = model$estimate
        )
    )
}
