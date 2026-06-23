#' Spatial causal mapping
#'
#' Build region-level causal scores from spatial multi-omics data.
#'
#' @param spatial_result Spatial multi-omics result table.
#'
#' @return Region-level causal map.
#' @export

spatial_causal_mapping <- function(spatial_result){

    required <- c("region", "Score")

    if(!all(required %in% names(spatial_result))){
        stop("Input must contain region and Score columns.")
    }

    out <- stats::aggregate(
        Score ~ region,
        data = spatial_result,
        FUN = mean
    )

    names(out) <- c("Region", "CausalScore")

    out <- out[order(out$CausalScore, decreasing = TRUE), ]

    rownames(out) <- NULL

    out
}
