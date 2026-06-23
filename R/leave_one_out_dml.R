#' Leave-One-SNP-Out DML
#'
#' Assess robustness by removing one SNP
#' at a time.
#'
#' @param data Harmonized GWAS data
#' @param learner ML learner
#'
#' @return Data frame
#'
#' @export

leave_one_out_dml <- function(

    data,
    learner="ranger"

){

    results <- data.frame(

        Removed=character(),
        Estimate=numeric()

    )

    for(i in 1:nrow(data)){

        tmp <-

            data[-i,]

        fit <-

            run_dml(

                tmp,
                learner=learner

            )

        results <-

            rbind(

                results,

                data.frame(

                    Removed=
                        data$SNP[i],

                    Estimate=
                        fit$estimate

                )

            )

    }

    results

}
