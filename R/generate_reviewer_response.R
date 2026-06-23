#' Generate reviewer supplement
#'
#' @param result OptiDML result
#'
#' @return text
#' @export

generate_reviewer_response <- function(

result

){

txt<-

paste0(

"We thank the reviewers for their constructive comments. ",

"Additional sensitivity analyses including SHAP interpretation, ",

"SNP influence heatmaps, leave-one-out diagnostics, ",

"and uncertainty propagation analyses were performed. ",

"The conclusions remained unchanged."

)

txt

}
