#' Generate Nature-style Figures
#'
#' @param result OptiDML result
#' @param output_dir output directory
#'
#' @return invisible list
#' @export

nature_figures <- function(

    result,
    output_dir="figures"

){

dir.create(

output_dir,

showWarnings=FALSE

)

p1<-

plot_shap(
result
)

p2<-

shap_dependence_plot(
result
)

p3<-

snp_influence_heatmap(
result
)

ggplot2::ggsave(

file.path(
output_dir,
"Figure2_SHAP.png"
),

p1,

width=7,
height=5

)

ggplot2::ggsave(

file.path(
output_dir,
"Figure3_dependence.png"
),

p2,

width=7,
height=5

)

ggplot2::ggsave(

file.path(
output_dir,
"Figure4_heatmap.png"
),

p3,

width=8,
height=6

)

invisible(
list(
shap=p1,
dependence=p2,
heatmap=p3
)
)

}
