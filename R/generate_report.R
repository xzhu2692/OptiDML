#' Generate Analysis Report
#'
#' This function generates a report from MR-DML results.
#'
#' @param data input data
#' @return a summary table
#' @export

generate_report <- function(model){

    res <- extract_results(model)

    cat(
        "\n",
        "=====================\n",
        "OptiDML REPORT\n",
        "=====================\n\n"
    )

    print(res)

    cat(
        "\nInterpretation:\n"
    )

    if(res$P.value < 0.05){

        cat(
            "Evidence for causal effect.\n"
        )

    } else {

        cat(
            "No significant causal effect.\n"
        )

    }

}