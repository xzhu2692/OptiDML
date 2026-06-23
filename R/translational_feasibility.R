#' Translational feasibility score
#'
#' Add feasibility score for clinical translation.
#'
#' @param trial_table Trial readiness table.
#' @param feasibility_database Optional database with drug and feasibility columns.
#'
#' @return Table with feasibility score.
#' @export

translational_feasibility <- function(
    trial_table,
    feasibility_database = NULL
){

    if(!"drug" %in% names(trial_table)){
        stop("trial_table must contain drug column.")
    }

    x <- trial_table

    if(is.null(feasibility_database)){

        x$FeasibilityScore <- 0.5

    } else {

        if(!all(c("drug", "feasibility") %in% names(feasibility_database))){
            stop("feasibility_database must contain drug and feasibility.")
        }

        x <- merge(
            x,
            feasibility_database,
            by = "drug",
            all.x = TRUE
        )

        x$FeasibilityScore <- ifelse(
            is.na(x$feasibility),
            0.5,
            x$feasibility
        )
    }

    x$TranslationalScore <- x$TrialReadinessScore +
        x$FeasibilityScore

    x <- x[
        order(
            x$TranslationalScore,
            decreasing = TRUE
        ),
    ]

    rownames(x) <- NULL

    x
}
