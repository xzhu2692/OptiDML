#' Memory report
#'
#' @param object R object.
#'
#' @return Data frame.
#' @export

memory_report <- function(object){

    data.frame(
        ObjectSizeMB = as.numeric(
            utils::object.size(object)
        ) / 1024^2
    )
}
