#' Run OptiDML
#'
#' Double Machine Learning for Mendelian Randomization.
#'
#' @param data Harmonised GWAS data.
#' @param n_folds Number of folds.
#'
#' @return DoubleML model.
#'
#' @export

run_dml <- function(
    data,
    n_folds = 5
){

    if(nrow(data) < 3){

        stop(
            paste(
                "Too few SNPs for DML:",
                nrow(data)
            )
        )

    }

    # ==========================
    # Feature Engineering
    # ==========================

    data <- create_features(data)

    # ==========================
    # SNP Weights
    # ==========================

    weights <- calculate_weights(data)

    # ==========================
    # Build DML Dataset
    # ==========================

    dml_data <- data.frame(

        beta.outcome =
            data$beta.outcome,

        beta.exposure =
            data$beta.exposure,

        se.exposure =
            data$se.exposure,

        af.exposure =
            data$af.exposure,

        F_statistic =
            data$F_statistic,

        z_exposure =
            data$z_exposure,

        abs_beta_exposure =
            data$abs_beta_exposure,

        logF =
            data$logF

    )

    dml_data <- stats::na.omit(dml_data)

    # ==========================
    # DoubleML Object
    # ==========================

    obj <- DoubleML::DoubleMLData$new(

        data = dml_data,

        y_col = "beta.outcome",

        d_cols = "beta.exposure",

        x_cols = c(
            "se.exposure",
            "af.exposure",
            "F_statistic",
            "z_exposure",
            "abs_beta_exposure",
            "logF"
        )

    )

    # ==========================
    # Learners
    # ==========================

    learner_l <- mlr3::lrn(
        "regr.ranger",
        num.trees = 500,
        importance = "impurity"
    )

    learner_m <- mlr3::lrn(
        "regr.ranger",
        num.trees = 500,
        importance = "impurity"
    )

    # ==========================
    # DML Model
    # ==========================

    model <- DoubleML::DoubleMLPLR$new(

        data = obj,

        ml_l = learner_l,

        ml_m = learner_m,

        n_folds = n_folds

    )

    model$fit(
        store_models = TRUE,
        store_predictions = TRUE
    )

    # ==========================
    # Store Metadata
    # ==========================

    attr(model, "weights") <- weights

    attr(model, "dml_data") <- dml_data

    attr(model, "learner_l") <- learner_l

    attr(model, "learner_m") <- learner_m

    # ==========================
    # Return Standard DML Object
    # ==========================

    return(model)

}