#' Benchmark MR methods
#'
#' @param n_sim simulations
#'
#' @return data.frame
#' @export

benchmark_engine <- function(

    n_sim=100

){

    res<-
        vector(
            "list",
            n_sim
        )

    for(i in seq_len(n_sim)){

        dat<-
            simulate_mr_data()

        out<-
            compare_all_methods(
                dat
            )

        out$simulation<-
            i

        res[[i]]<-
            out

    }

    do.call(
        rbind,
        res
    )

}
