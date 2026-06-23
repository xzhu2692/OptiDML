#' Profile memory
#'
#' @param object Object to profile.
#'
#' @return Memory table.
#' @export

profile_memory <- function(object){

    data.frame(
        ObjectSizeMB = as.numeric(
            utils::object.size(object)
        ) / 1024^2
    )
}
