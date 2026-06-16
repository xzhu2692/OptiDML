#' Run sensitivity analyses
#'
#' Perform sensitivity analyses for MR.
#'
#' @param data Harmonised GWAS data
#'
#' @return List of sensitivity results
#'
#' @export

run_sensitivity <- function(data){

    out <- list()

    try({

        out$egger <- mr_egger(data)

    },silent=TRUE)

    try({

        out$steiger <- steiger_test(data)

    },silent=TRUE)

    try({

        out$presso <- mr_presso(data)

    },silent=TRUE)
	
	try({

        out$leave_one_out <- mr_leave_one_out(data)

    },silent=TRUE)

    out

}
