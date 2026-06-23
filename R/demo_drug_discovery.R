#' Demo drug target discovery
#'
#' @return Drug target object.
#' @export

demo_drug_discovery <- function(){

    targets <- data.frame(
        target = paste0("Gene", 1:10),
        estimate = stats::rnorm(10),
        p = stats::runif(10, 1e-6, 0.05)
    )

    drug_target_engine(targets)
}
