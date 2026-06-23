#' Dashboard HTML Report
#'
#' @param result OptiDML result
#' @param file output html
#'
#' @return html path
#' @export

dashboard_report <- function(

result,

file=
"dashboard.html"

){

nature_figures(
result
)

html<-

paste0(

"<html>",

"<body>",

"<h1>OptiDML Dashboard</h1>",

"<h2>Main result</h2>",

"<p>Estimate: ",

round(
result$model$estimate,
4
),

"</p>",

"<img src='figures/Figure2_SHAP.png'>",

"<br>",

"<img src='figures/Figure3_dependence.png'>",

"<br>",

"<img src='figures/Figure4_heatmap.png'>",

"</body></html>"

)

writeLines(

html,

file

)

file

}
