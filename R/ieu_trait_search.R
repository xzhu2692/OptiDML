#' IEU trait search helper
#'
#' Offline-safe trait search placeholder.
#'
#' @param keyword Search keyword.
#'
#' @return Data frame.
#' @export

ieu_trait_search <- function(keyword){

    data.frame(
        keyword = keyword,
        suggested_query = paste0(
            "Search OpenGWAS / IEU for trait: ",
            keyword
        ),
        stringsAsFactors = FALSE
    )
}
