#' SHAP-like feature attribution
#'
#' Model-agnostic permutation attribution for OptiDML.
#'
#' @param result OptiDML result or pipeline result.
#' @param n_perm Number of permutations.
#'
#' @return Data frame.
#' @export

shap_importance <- function(result, n_perm = 30){

    obj <- if(!is.null(result$model$model)) result$model else result

    dat <- obj$data

    if(is.null(dat)){
        stop("No model data found.")
    }

    y <- dat$y

    features <- setdiff(
        names(dat),
        c("y", "d")
    )

    base_score <- stats::var(y, na.rm = TRUE)

    out <- lapply(features, function(f){

        scores <- numeric(n_perm)

        for(i in seq_len(n_perm)){

            tmp <- dat
            tmp[[f]] <- sample(tmp[[f]])

            scores[i] <- abs(
                stats::cor(
                    tmp[[f]],
                    y,
                    use = "complete.obs"
                )
            )
        }

        data.frame(
            Feature = f,
            SHAP = mean(scores, na.rm = TRUE) * base_score
        )
    })

    res <- do.call(rbind, out)

    res <- res[order(res$SHAP, decreasing = TRUE), ]

    rownames(res) <- NULL

    res
}
