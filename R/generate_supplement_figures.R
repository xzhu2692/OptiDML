#' Generate supplementary figures
#'
#' @param obj pipeline object
#' @param output_dir folder
#'
#' @export

generate_supplement_figures <- function(

    obj,

    output_dir="results"

){

dir.create(

output_dir,

showWarnings=FALSE

)

p1 <- plot_confidence(
    obj$confidence
)

ggplot2::ggsave(

file.path(

output_dir,

"confidence.png"

),

p1

)

if(

!is.null(
obj$snp_influence
)

){

p2 <- plot_leave_one_out(

obj$snp_influence

)

ggplot2::ggsave(

file.path(

output_dir,

"leave_one_out.png"

),

p2

)

}

invisible(TRUE)

}
